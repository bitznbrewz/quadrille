open! Core
open Quadrille_table
open Quadrille_table_server
module S = Rules_session
module P = Protocol

let state t viewer = S.project_rules_state t ~viewer ~seats_readiness:[]

let view ?(viewer = Viewer.Seat 0) t =
  S.project_view_interned t ~catalog:(View.Card_catalog.create ()) ~viewer |> fst
;;

let frame t seat seq action =
  let decision_id = Option.value_exn (state t (Seat seat)).decision_id in
  P.encode_client_msg (Rules_action { seq; decision_id; action })
;;

let submit t seat wire =
  match P.decode_client_msg wire |> Or_error.ok_exn with
  | Rules_action { seq = _; decision_id; action } ->
    S.apply_human_action t ~seat ~decision_id action
  | _ -> failwith "Expected rules action"
;;

let seats_with ?(card_art = String.Map.empty) spell =
  let catalog =
    Quadrille_core.Catalog.load_sexp_file "../../catalogs/edh_staples.sexp"
    |> Or_error.ok_exn
  in
  let deck =
    Quadrille_core.Decklist.of_string
      (sprintf
         "Commander: Veyran, Voice of Duality\nDeck:\n49 Island\n49 Mountain\n1 %s\n"
         spell)
    |> Or_error.ok_exn
    |> Quadrille_rules.Deck.of_decklist ~catalog
    |> Result.ok_or_failwith
  in
  List.init 3 ~f:(fun seat ->
    { S.Seat_setup.seat
    ; name = sprintf "Seat%d" seat
    ; bot = None
    ; deck =
        { Rules_deck.deck
        ; card_art
        ; commander_name = deck.commander.name
        ; deck_name = deck.name
        }
    })
;;

let%test_unit "A response to Expressive Iteration cannot choose the next card, even \
               after restore"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let seats = seats_with "Expressive Iteration" in
    let room_code = "stale-action" in
    let on_update ~new_logs:_ = () in
    let on_bots_changed () = () in
    let%bind t =
      S.create ~room_code ~seed:15 ~seats ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    let apply seat action =
      submit t seat (frame t seat 1 action) |> Result.ok_or_failwith
    in
    let first = P.Rules_action.Choose_option_indices { indices = [ 0 ] } in
    List.iter [ 0; 1; 2 ] ~f:(fun seat ->
      S.set_hold_priority t ~seat true |> Result.ok_or_failwith;
      apply seat first);
    let rec seek fuel spells =
      if fuel = 0 then failwith "Never reached Expressive Iteration";
      let%bind () = S.advance_until_human_or_done t in
      let seat = (state t (Seat 0)).awaiting_seat |> Option.value_exn in
      let continue action remaining =
        apply seat action;
        seek (fuel - 1) remaining
      in
      match (state t (Seat seat)).pending_prompt with
      | Some (Priority { choices }) ->
        let choice =
          List.find choices ~f:(fun c ->
            seat = 0
            && (view t).active_player = 0
            &&
            match c.kind, spells with
            | (Play_land { card_name; _ } | Cast_spell { card_name; _ }), name :: _ ->
              String.equal name card_name
            | _ -> false)
        in
        (match choice with
         | None -> continue (Pass { standing_yield = None }) spells
         | Some c ->
           continue (Choose_legal_index { index = c.index }) (List.tl_exn spells))
      | Some (Declare_attackers _) ->
        continue (Declare_attackers { assignments = [] }) spells
      | Some (Declare_blockers _) ->
        continue (Declare_blockers { assignments = [] }) spells
      | Some (Choose_options { header = "Put one card into your hand"; options; _ })
        when List.is_empty spells ->
        assert (seat = 0 && List.length options = 3);
        return ()
      | Some (Choose_options { min_choices; _ })
        when seat <> 0 && not (List.is_empty spells) ->
        (* The other two players discard to seven on their first cleanup. *)
        continue
          (Choose_option_indices { indices = List.init min_choices ~f:Fn.id })
          spells
      | prompt ->
        raise_s
          [%message "Unexpected decision" (seat : int) (prompt : P.Rules_prompt.t option)]
    in
    let%bind () = seek 500 [ "Island"; "Mountain"; "Expressive Iteration" ] in
    let previous = frame t 0 100 first in
    let double_click = frame t 0 101 first in
    submit t 0 previous |> Result.ok_or_failwith;
    let%bind () = S.advance_until_human_or_done t in
    let before = state t (Seat 0) in
    (match before.pending_prompt with
     | Some (Choose_options { header = "Put one card on the bottom"; options; _ }) ->
       [%test_eq: string list] [ "Mountain (#80)"; "Island (#48)" ] options
     | _ -> failwith "Missing second choice");
    let persisted =
      S.export_persisted_state t
      |> S.Persisted_state.yojson_of_t
      |> S.Persisted_state.t_of_yojson
    in
    let prefix_trace =
      Quadrille_pod.Replay_journal.engine_event_trace (S.export_replay_journal t).events
      |> List.drop_last_exn
    in
    let check t index expected =
      let%bind () = S.advance_until_human_or_done t in
      List.iter [ Viewer.Seat 1; Seat 2; Spectator ] ~f:(fun viewer ->
        let other = state t viewer in
        assert (Option.is_none other.pending_prompt && Option.is_none other.decision_id));
      let version = S.version t in
      let journal = S.export_replay_journal t in
      let fresh = frame t 0 102 (Choose_option_indices { indices = [ index ] }) in
      List.iter
        [ 1, fresh
        ; 0, previous
        ; 0, double_click
        ; ( 0
          , {|["Rules_action",{"seq":103,"action":["Choose_option_indices",{"indices":[0]}]}]|}
          )
        ]
        ~f:(fun (seat, msg) ->
          assert (Result.is_error (submit t seat msg));
          [%test_eq: int] version (S.version t);
          [%test_eq: P.Rules_state_view.t] before (state t (Seat 0)));
      [%test_eq: int]
        (List.length journal.steps)
        (List.length (S.export_replay_journal t).steps);
      submit t 0 fresh |> Result.ok_or_failwith;
      let%bind () = S.advance_until_human_or_done t in
      let p = List.find_exn (view t).players ~f:(fun p -> p.seat = 0) in
      [%test_eq: int] expected (List.hd_exn p.exile).id;
      let journal = S.export_replay_journal t in
      let report =
        S.verify_replay_journal ~check_invariants:true journal |> Result.ok_or_failwith
      in
      [%test_eq: string] journal.final_event_digest report.digest;
      let snapshot = S.export_persisted_state t in
      S.close t;
      return snapshot
    in
    let%bind mountain = check t 1 80 in
    let%bind restored =
      S.restore ~room_code ~persisted ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    let%bind island = check restored 0 48 in
    (* The final cards differ despite the same visible gameplay events. *)
    assert (Option.is_some mountain.snapshot_event_digest);
    [%test_eq: string option] mountain.snapshot_event_digest island.snapshot_event_digest;
    let restore persisted =
      S.restore ~room_code ~persisted ~on_update ~on_bots_changed ()
    in
    let reject persisted =
      match%map restore persisted with
      | Ok session ->
        S.close session;
        failwith "Restored altered choices with a matching event digest"
      | Error msg -> assert (String.is_substring msg ~substring:"step")
    in
    let%bind () = reject { mountain with steps = island.steps } in
    let%bind () = reject { mountain with steps = persisted.steps } in
    (* A matching digest over a shorter trace cannot authorize a different engine state
       reached by the very same last recorded action. *)
    let%bind () =
      Deferred.List.iter [ true; false ] ~how:`Sequential ~f:(fun legacy_counters ->
        let digest =
          Quadrille_pod.Replay_journal.snapshot_digest ~legacy_counters prefix_trace
        in
        Deferred.List.iter
          [ persisted.steps; island.steps ]
          ~how:`Sequential
          ~f:(fun steps ->
            let shortened =
              { persisted with
                steps
              ; snapshot_engine_event_count = Some (List.length prefix_trace)
              ; snapshot_event_digest = Some digest
              }
            in
            match%map restore shortened with
            | Error msg -> assert (String.is_substring msg ~substring:"event")
            | Ok wrong ->
              S.close wrong;
              failwith "Restored a shorter trace for the same inputs"))
    in
    (* A snapshot can precede a valid suffix replayed from the room log. *)
    let%bind intact =
      restore { persisted with steps = island.steps } >>| Result.ok_or_failwith
    in
    let player = List.find_exn (view intact).players ~f:(fun p -> p.seat = 0) in
    [%test_eq: int] 48 (List.hd_exn player.exile).id;
    S.close intact;
    (* This prefix has no counters. Removing the version therefore gives the exact
       pre-provenance checksum. *)
    let original_digest =
      String.chop_prefix_exn (Option.value_exn island.snapshot_event_digest) ~prefix:"v2:"
    in
    let legacy =
      let old = { island with snapshot_event_digest = Some original_digest } in
      match S.Persisted_state.yojson_of_t old with
      | `Assoc fields ->
        S.Persisted_state.t_of_yojson
          (`Assoc (List.Assoc.remove fields "snapshot_step_digest" ~equal:String.equal))
      | _ -> failwith "Expected persisted room"
    in
    assert (Option.is_none legacy.snapshot_step_digest);
    let%map old = restore legacy >>| Result.ok_or_failwith in
    S.close old)
;;

let%test_unit "An old Keep must not silently become the first bottom choice in a duel" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let module Journal = Quadrille_pod.Replay_journal in
    let seats =
      List.take Quadrille_rules.Sample_decks.default_pod 2
      |> List.mapi ~f:(fun seat (_, deck) ->
        { S.Seat_setup.seat
        ; name = sprintf "Seat%d" seat
        ; bot = None
        ; deck =
            { Rules_deck.deck
            ; card_art = String.Map.empty
            ; commander_name = deck.commander.name
            ; deck_name = deck.name
            }
        })
    in
    let room_code = "legacy-round" in
    let on_update ~new_logs:_ = ()
    and on_bots_changed () = () in
    let%bind t =
      S.create
        ~room_code
        ~initial_version:11
        ~seed:103
        ~seats
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    let play seat seq i =
      let action = P.Rules_action.Choose_option_indices { indices = [ i ] } in
      submit t seat (frame t seat seq action) |> Result.ok_or_failwith
    in
    let old_state s =
      match S.Persisted_state.yojson_of_t s with
      | `Assoc fields ->
        S.Persisted_state.t_of_yojson
          (`Assoc (List.Assoc.remove fields "round_mulligans" ~equal:String.equal))
      | _ -> failwith "Expected a room snapshot"
    in
    let old_journal j =
      match Journal.sexp_of_t j with
      | Sexp.List xs ->
        Journal.t_of_sexp
          (Sexp.List
             (List.filter xs ~f:(function
               | Sexp.List (Atom "round_mulligans" :: _) -> false
               | _ -> true)))
      | _ -> failwith "Expected a journal"
    in
    let restore persisted =
      S.restore ~room_code ~persisted ~on_update ~on_bots_changed ()
    in
    let check ~compatible =
      let saved = S.export_persisted_state t
      and j = S.export_replay_journal t in
      let%bind current = restore saved >>| Result.ok_or_failwith in
      assert (P.Rules_state_view.equal (state current (Seat 1)) (state t (Seat 1)));
      S.close current;
      ignore (Journal.verify j |> Result.ok_or_failwith : Journal.Verify_report.t);
      let%map old = restore (old_state saved) in
      let check_result = function
        | Ok _ -> assert compatible
        | Error msg ->
          assert ((not compatible) && String.is_substring msg ~substring:"mulligan")
      in
      check_result (Result.map old ~f:S.close);
      check_result (Journal.verify (old_journal j))
    in
    play 0 1 0;
    let%bind () = check ~compatible:true in
    let base = S.export_persisted_state t in
    play 1 2 1;
    let%bind () = check ~compatible:false in
    (* Legacy engines still offered a Keep here. The index and both digests match, yet its
       seven cards and our six represent different states. *)
    play 1 3 0;
    let%bind () = check ~compatible:false in
    let steps = (S.export_persisted_state t).steps in
    let%map from_log = restore { (old_state base) with steps } in
    assert (Result.is_error from_log);
    S.close t)
;;

(* Reach actual spell choices through ordinary seated actions so the replay includes every
   step needed to restore the pending decision. *)
let on_update ~new_logs:_ = ()
let on_bots_changed () = ()
let apply t seat action = submit t seat (frame t seat 1 action) |> Result.ok_or_failwith

let ready_game ?extra_defs ~room_code seats =
  let open Async in
  let%map t =
    S.create ~room_code ~seed:15 ~seats ?extra_defs ~on_update ~on_bots_changed ()
    >>| Result.ok_or_failwith
  in
  List.iter [ 0; 1; 2 ] ~f:(fun seat ->
    S.set_hold_priority t ~seat true |> Result.ok_or_failwith;
    apply t seat (Choose_option_indices { indices = [ 0 ] }));
  t
;;

let seek_choice t label ~matches =
  let open Async in
  let rec seek fuel =
    if fuel = 0 then failwith ("Could not reach " ^ label);
    let%bind () = S.advance_until_human_or_done t in
    let seat = (state t (Seat 0)).awaiting_seat |> Option.value_exn in
    let continue action =
      apply t seat action;
      seek (fuel - 1)
    in
    match (state t (Seat seat)).pending_prompt with
    | Some (Priority { choices }) ->
      let find f =
        List.find choices ~f:(fun c -> seat = 0 && (view t).active_player = 0 && f c.kind)
      in
      (match find matches with
       | Some c -> return c
       | None ->
         (match
            find (function
              | Play_land _ -> true
              | _ -> false)
          with
          | None -> continue (Pass { standing_yield = None })
          | Some c -> continue (Choose_legal_index { index = c.index })))
    | Some (Declare_attackers _) -> continue (Declare_attackers { assignments = [] })
    | Some (Choose_options { header; min_choices; _ })
      when String.is_prefix header ~prefix:"Cleanup" ->
      continue (Choose_option_indices { indices = List.init min_choices ~f:Fn.id })
    | prompt -> raise_s [%message "Unexpected prompt" (prompt : P.Rules_prompt.t option)]
  in
  seek 500
;;

let seek_spell ?(min_lands = 0) t label =
  let open Async in
  let%map choice =
    seek_choice t label ~matches:(function
      | Cast_spell { card_name; _ } ->
        String.equal card_name label
        && List.length (List.hd_exn (view t).players).battlefield >= min_lands
      | Pass | Play_land _ | Special_action _ -> false)
  in
  choice.index
;;

let reach_action t label =
  let open Async in
  let%map index = seek_spell t label in
  apply t 0 (Choose_legal_index { index });
  t
;;

let%test_unit "A private payment estimate leaves no action or event, and matches the cast" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let%bind t = ready_game ~room_code:"payment-preview" (seats_with "Sol Ring") in
    let%map index = seek_spell ~min_lands:2 t "Sol Ring" in
    let before = state t (Seat 0) in
    let decision_id = Option.value_exn before.decision_id in
    let version = S.version t in
    let journal = S.export_replay_journal t in
    let preview ?(seat = 0) ?(id = decision_id) ?(choice = index) leave_open =
      S.preview_payment t ~seat ~decision_id:id { index = choice; leave_open }
    in
    assert (Result.is_error (preview ~seat:1 []));
    assert (Result.is_error (preview ~id:(decision_id - 1) []));
    assert (Result.is_error (preview ~choice:(-1) []));
    assert (Result.is_error (preview ~choice:9999 []));
    assert (Result.is_error (preview [ G ]));
    assert (Result.is_error (preview (List.init 17 ~f:(fun _ -> Quadrille_protocol.Card.Color.U))));
    let color : Quadrille_protocol.Card.Color.t =
      if Result.is_ok (preview [ U ]) then U else R
    in
    let estimate = preview [ color ] |> Result.ok_or_failwith in
    [%test_eq: int] 1 (List.length estimate.tapped);
    assert (estimate.open_sources >= 1 && List.is_empty estimate.spent);
    [%test_eq: int] version (S.version t);
    [%test_eq: P.Rules_state_view.t] before (state t (Seat 0));
    let after = S.export_replay_journal t in
    [%test_eq: int] (List.length journal.steps) (List.length after.steps);
    [%test_eq: string] journal.final_event_digest after.final_event_digest;
    let permanents () = (List.hd_exn (view t).players).battlefield in
    assert (not (List.exists (permanents ()) ~f:(fun obj -> obj.tapped)));
    apply t 0 (Choose_with_mana { index; leave_open = [ color ] });
    assert (Result.is_error (preview []));
    [%test_eq: int list]
      estimate.tapped
      (List.filter_map (permanents ()) ~f:(fun obj -> Option.some_if obj.tapped obj.id));
    let journal = S.export_replay_journal t in
    let report =
      S.verify_replay_journal ~check_invariants:true journal |> Result.ok_or_failwith
    in
    [%test_eq: string] journal.final_event_digest report.digest;
    S.close t)
;;

let%test_unit "Preview distinguishes land and pass from a fetch activation, with life and sacrifice costs" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let name = "Scalding Tarn" in
    let%bind t = ready_game ~room_code:"activation-preview" (seats_with name) in
    let%bind play =
      seek_choice t name ~matches:(function
        | Play_land { card_name; _ } -> String.equal name card_name
        | Pass | Cast_spell _ | Special_action _ -> false)
    in
    let id =
      match play.kind with
      | Play_land { card_id; _ } -> card_id
      | Pass | Cast_spell _ | Special_action _ -> failwith "Expected a land"
    in
    let preview index leave_open =
      let decision_id = Option.value_exn (state t (Seat 0)).decision_id in
      S.preview_payment t ~seat:0 ~decision_id { index; leave_open }
    in
    let pass =
      match (state t (Seat 0)).pending_prompt with
      | Some (Priority { choices }) ->
        List.find_exn choices ~f:(fun c -> P.Rules_legal_choice.equal_kind c.kind Pass)
      | prompt -> raise_s [%message "Expected priority" (prompt : P.Rules_prompt.t option)]
    in
    assert (Result.is_error (preview pass.index []));
    assert (Result.is_error (preview play.index []));
    apply t 0 (Choose_legal_index { index = play.index });
    let%map ability =
      seek_choice t name ~matches:(function
        | Cast_spell { card_id; _ } -> id = card_id
        | Pass | Play_land _ | Special_action _ -> false)
    in
    let player () = List.hd_exn (view t).players in
    let before = player () in
    let journal = S.export_replay_journal t in
    assert (Result.is_error (preview ability.index [ U ]));
    let unsupported = P.Rules_action.Choose_with_mana { index = ability.index; leave_open = [ U ] } in
    assert (Result.is_error (submit t 0 (frame t 0 1 unsupported)));
    let estimate = preview ability.index [] |> Result.ok_or_failwith in
    assert (estimate.is_activation && not estimate.needs_choice);
    [%test_eq: int list] [ id ] estimate.spent;
    [%test_eq: int list] [] estimate.tapped;
    [%test_eq: int] 1 estimate.life_paid;
    [%test_eq: View.Player_view.t] before (player ());
    [%test_eq: string] journal.final_event_digest (S.export_replay_journal t).final_event_digest;
    apply t 0 (Choose_legal_index { index = ability.index });
    [%test_eq: int] (before.life - estimate.life_paid) (player ()).life;
    assert (List.exists (player ()).graveyard ~f:(fun obj -> obj.id = id));
    S.close t)
;;

let%test_unit "An X-spell preview reports the pending choice without entering it" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let name = "Prosperity" in
    let%bind t = ready_game ~room_code:"x-preview" (seats_with name) in
    let%map index = seek_spell ~min_lands:2 t name in
    let before = state t (Seat 0) in
    let decision_id = Option.value_exn before.decision_id in
    let estimate =
      S.preview_payment t ~seat:0 ~decision_id { index; leave_open = [] }
      |> Result.ok_or_failwith
    in
    assert (estimate.needs_choice && not estimate.is_activation);
    [%test_eq: P.Rules_state_view.t] before (state t (Seat 0));
    apply t 0 (Choose_legal_index { index });
    (match (state t (Seat 0)).pending_prompt with
     | Some (Choose_options { options; _ }) -> assert (List.length options > 1)
     | prompt -> raise_s [%message "Expected X choice" (prompt : P.Rules_prompt.t option)]);
    S.close t)
;;

let reach_spell ?card_art ?label ?seats ?extra_defs ~room_code spell =
  let open Async in
  let seats = Option.value_or_thunk seats ~default:(fun () -> seats_with ?card_art spell) in
  let%bind t = ready_game ?extra_defs ~room_code seats in
  reach_action t (Option.value label ~default:spell)
;;

let rec next_choice t =
  let open Async in
  let%bind () = S.advance_until_human_or_done t in
  let seat = (state t (Seat 0)).awaiting_seat |> Option.value_exn in
  match (state t (Seat seat)).pending_prompt with
  | Some (Priority _) ->
    assert (not (List.is_empty (view t).stack));
    apply t seat (Pass { standing_yield = None });
    next_choice t
  | Some (Choose_options { header; options; _ }) -> return (seat, header, options)
  | prompt ->
    raise_s [%message "Expected spell choice" (prompt : P.Rules_prompt.t option)]
;;

let%test_unit "Gifts Ungiven reveals the final cards to all seats and spectators through \
               restore"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let room_code = "gifts-reveal" in
    let%bind t = reach_spell ~room_code "Gifts Ungiven" in
    let check t expected =
      List.iter [ Viewer.Seat 0; Seat 1; Seat 2; Spectator ] ~f:(fun viewer ->
        let v = view t ~viewer in
        [%test_eq: string list] expected v.alerts;
        assert (Option.is_none v.library_view))
    in
    let select name =
      let%map seat, header, options = next_choice t in
      assert (seat = 0 && String.is_prefix header ~prefix:"Gifts Ungiven");
      check t [];
      let index =
        List.findi_exn options ~f:(fun _ text -> String.is_prefix text ~prefix:name)
        |> fst
      in
      apply t 0 (Choose_option_indices { indices = [ index ] })
    in
    let%bind () = select "Mountain" in
    let%bind () = select "Island" in
    let%bind seat, _, options = next_choice t in
    assert (seat <> 0 && List.length options = 2);
    let shown = [ "Seat0 revealed Island, Mountain." ] in
    check t shown;
    let snapshot = S.export_persisted_state t in
    S.close t;
    let%bind restored =
      S.restore ~room_code ~persisted:snapshot ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    let%bind again, _, same = next_choice restored in
    [%test_eq: int * string list] (seat, options) (again, same);
    check restored shown;
    apply restored again (Choose_option_indices { indices = [ 0; 1 ] });
    let%bind owner, _, order = next_choice restored in
    assert (owner = 0 && List.length order = 2);
    check restored shown;
    apply restored owner (Choose_option_indices { indices = [ 1; 0 ] });
    let%map () = S.advance_until_human_or_done restored in
    check restored [];
    let journal = S.export_replay_journal restored in
    ignore
      (S.verify_replay_journal ~check_invariants:true journal |> Result.ok_or_failwith);
    S.close restored)
;;

let%test_unit "Damage division survives room restore with both arrows for every viewer" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let room_code = "bolt-division" in
    let%bind t = reach_spell ~room_code "Forked Bolt" in
    let%bind seat, header, options = next_choice t in
    assert (seat = 0 && String.equal header "Divide damage");
    let index =
      List.findi_exn options ~f:(fun _ s -> String.is_prefix s ~prefix:"Split with")
      |> fst
    in
    apply t seat (Choose_option_indices { indices = [ index ] });
    let%bind () = S.advance_until_human_or_done t in
    let check t =
      let first = List.hd_exn (view t).stack in
      List.iter [ Viewer.Seat 0; Seat 1; Seat 2; Spectator ] ~f:(fun viewer ->
        let v = view t ~viewer in
        let item = List.hd_exn v.stack in
        [%test_eq: string] "Forked Bolt — 1 damage each" item.label;
        [%test_eq: Target.t list] first.targets item.targets;
        [%test_eq: int]
          2
          (List.length (List.dedup_and_sort item.targets ~compare:Target.compare));
        [%test_eq: Arrow.t list]
          (List.map item.targets ~f:(fun target ->
             { Arrow.source = Stack_item item.id; target }))
          v.arrows);
      first.targets
    in
    let before = check t in
    let persisted = S.export_persisted_state t in
    S.close t;
    let%bind restored =
      S.restore ~room_code ~persisted ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    let%map () = S.advance_until_human_or_done restored in
    [%test_eq: Target.t list] before (check restored);
    ignore
      (S.verify_replay_journal ~check_invariants:true (S.export_replay_journal restored)
       |> Result.ok_or_failwith);
    S.close restored)
;;

let%test_unit "Card previews show the selected Harnfel face on the stack and battlefield" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let front = "Birgi, God of Storytelling" in
    let back = "Harnfel, Horn of Bounty" in
    let label = front ^ " [" ^ back ^ "]" in
    let text =
      "Discard a card: Exile the top two cards of your library. You may play those cards \
       this turn."
    in
    let front_ref =
      Card_ref.simple
        ~image_uri:"birgi.jpg"
        ~oracle_text:"Cast a spell"
        ~cmc:3
        ~power:"3"
        ~toughness:"3"
        front
    in
    let back_ref =
      Card_ref.simple
        ~image_uri:"harnfel.jpg"
        ~type_line:"Legendary Artifact"
        ~mana_cost:"{4}{R}"
        ~oracle_text:text
        ~cmc:5
        back
    in
    let art =
      { front_ref with
        name = front ^ " // " ^ back
      ; faces = front_ref.faces @ back_ref.faces
      }
    in
    let run with_art =
      let room_code = if with_art then "harnfel-art" else "harnfel" in
      let card_art =
        if with_art
        then String.Map.singleton (String.lowercase front) art
        else String.Map.empty
      in
      let%bind t = reach_spell ~card_art ~label ~room_code front in
      let inspect ~stack =
        List.iter [ Viewer.Seat 0; Seat 1; Seat 2; Spectator ] ~f:(fun viewer ->
          let catalog = View.Card_catalog.create () in
          let v, _ = S.project_view_interned t ~catalog ~viewer in
          let card id =
            View.Card_catalog.find catalog (Option.value_exn id) |> Option.value_exn
          in
          let shown =
            if stack
            then (
              let item = List.hd_exn v.stack in
              [%test_eq: string] back item.label;
              card item.card_id)
            else
              List.find_map_exn (List.hd_exn v.players).battlefield ~f:(fun o ->
                let c = card o.card_id in
                Option.some_if (String.equal c.name back) c)
          in
          [%test_eq: string] back shown.name;
          [%test_eq: string] text shown.oracle_text;
          [%test_eq: int] 5 shown.cmc;
          [%test_eq: string option] None shown.power;
          assert (String.is_substring shown.type_line ~substring:"Artifact");
          let face = List.hd_exn shown.faces in
          [%test_eq: string] back face.name;
          if with_art then [%test_eq: string option] (Some "harnfel.jpg") face.image_uri)
      in
      let%bind () = S.advance_until_human_or_done t in
      inspect ~stack:true;
      let rec resolve n =
        if List.is_empty (view t).stack
        then return ()
        else (
          assert (n > 0);
          let seat = Option.value_exn (state t (Seat 0)).awaiting_seat in
          apply t seat (Pass { standing_yield = None });
          let%bind () = S.advance_until_human_or_done t in
          resolve (n - 1))
      in
      let%map () = resolve 4 in
      inspect ~stack:false;
      S.close t
    in
    Deferred.List.iter [ true; false ] ~how:`Sequential ~f:run)
;;

let%test_unit "Prepared spell uses the creature ID, survives restore and replays as an \
               independent cast"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let seats = seats_with "Blazing Firesinger // Seething Song" in
    let room_code = "prepared" in
    let on_update ~new_logs:_ = ()
    and on_bots_changed () = () in
    let%bind t =
      S.create ~room_code ~seed:15 ~seats ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    let apply t seat action =
      submit t seat (frame t seat 1 action) |> Result.ok_or_failwith
    in
    List.iter [ 0; 1; 2 ] ~f:(fun seat ->
      S.set_hold_priority t ~seat true |> Result.ok_or_failwith;
      apply t seat (Choose_option_indices { indices = [ 0 ] }));
    let rec seek fuel lands =
      if fuel = 0 then failwith "Never offered the prepared instant";
      let%bind () = S.advance_until_human_or_done t in
      let seat = (state t (Seat 0)).awaiting_seat |> Option.value_exn in
      let continue action lands =
        apply t seat action;
        seek (fuel - 1) lands
      in
      match (state t (Seat seat)).pending_prompt with
      | Some (Priority { choices }) ->
        let priority_choice =
          List.find_map choices ~f:(fun c ->
            if seat <> 0
            then None
            else (
              match c.kind with
              | Cast_spell { card_name = "Seething Song"; card_id; _ } ->
                Some (`Ready card_id)
              | Cast_spell { card_name = "Blazing Firesinger"; _ } ->
                Some (`Play (c.index, lands))
              | Play_land { card_name; _ }
                when lands < 3 && (lands > 0 || String.equal card_name "Mountain") ->
                Some (`Play (c.index, lands + 1))
              | _ -> None))
        in
        (match priority_choice with
         | Some (`Ready id) -> return id
         | Some (`Play (index, lands)) -> continue (Choose_legal_index { index }) lands
         | None -> continue (Pass { standing_yield = None }) lands)
      | Some (Declare_attackers _) ->
        continue (Declare_attackers { assignments = [] }) lands
      | Some (Declare_blockers _) ->
        continue (Declare_blockers { assignments = [] }) lands
      | Some (Choose_options { min_choices; options; _ }) ->
        let indices =
          List.filter_mapi options ~f:(fun i opt ->
            Option.some_if (not (String.is_substring opt ~substring:"Firesinger")) i)
        in
        continue (Choose_option_indices { indices = List.take indices min_choices }) lands
      | prompt ->
        raise_s [%message "Unexpected prompt" (prompt : P.Rules_prompt.t option)]
    in
    let%bind id = seek 800 0 in
    let check t expected =
      List.iter [ Viewer.Spectator; Seat 0; Seat 1 ] ~f:(fun viewer ->
        let p = List.find_exn (view ~viewer t).players ~f:(fun p -> p.seat = 0) in
        let obj = List.find_exn p.battlefield ~f:(fun o -> o.id = id) in
        [%test_eq: string option] expected obj.prepared_spell)
    in
    check t (Some "Seething Song");
    let persisted = S.export_persisted_state t in
    S.close t;
    let%bind t =
      S.restore ~room_code ~persisted ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    let%bind () = S.advance_until_human_or_done t in
    check t (Some "Seething Song");
    let player = state t (Seat 0) in
    assert (List.mem player.playable_card_ids id ~equal:Int.equal);
    assert (List.is_empty (state t Spectator).playable_card_ids);
    let index =
      match player.pending_prompt with
      | Some (Priority { choices }) ->
        List.find_map_exn choices ~f:(fun c ->
          match c.kind with
          | Cast_spell { card_name = "Seething Song"; card_id; _ } when id = card_id ->
            Some c.index
          | _ -> None)
      | _ -> failwith "Expected a priority prompt"
    in
    apply t 0 (Choose_legal_index { index });
    let%map () = S.advance_until_human_or_done t in
    check t None;
    List.iter [ Viewer.Seat 0; Seat 1; Spectator ] ~f:(fun viewer ->
      let catalog = View.Card_catalog.create () in
      let v, _ = S.project_view_interned t ~catalog ~viewer in
      let song = List.hd_exn v.stack in
      [%test_eq: Stack_item_kind.t] (Card id) song.kind;
      assert (String.is_substring song.label ~substring:"Seething Song");
      let face =
        View.Card_catalog.find catalog (Option.value_exn song.card_id) |> Option.value_exn
      in
      [%test_eq: string] "Seething Song" face.name;
      [%test_eq: int] 3 face.cmc;
      assert (not face.is_permanent));
    let journal = S.export_replay_journal t in
    let report =
      S.verify_replay_journal ~check_invariants:true journal |> Result.ok_or_failwith
    in
    [%test_eq: string] journal.final_event_digest report.digest;
    S.close t)
;;

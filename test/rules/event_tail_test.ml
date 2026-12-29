open! Core
open Quadrille_protocol
open Quadrille_rules
open Audit_scenario

let%test_unit "Event batches preserve rollback, cast attribution and simultaneous deeds" =
  let t = engine () in
  let spell = I.put_in_hand t ~owner:Seat_0 (card "End the Festivities") in
  I.add_mana t Seat_0 (Color R) 1;
  let index = cast_index (priority t Seat_0) spell |> Option.value_exn in
  let action = Action.Choose_legal_index { index; mana_constraint = None } in
  let since after_seq = Cr_engine.events_since t ~after_seq in
  let initial = Cr_engine.events t in
  let cutoff = (List.last_exn initial).seq in
  [%test_eq: Event.t list] initial (since Ids.Event_seq.zero);
  assert (I.probe_action_legal t Seat_0 action);
  [%test_eq: Event.t list] [] (since cutoff);
  let before = I.gameplay_snapshot t in
  assert (Result.is_error (Cr_engine.apply_action t Seat_1 action));
  [%test_eq: Sexp.t] before (I.gameplay_snapshot t);
  act t Seat_0 action;
  let pending = since cutoff in
  let cast_seq =
    match pending with
    | [ { payload = Illegal_action_rejected _; _ }; { seq; payload = Spell_cast _; _ } ]
      -> seq
    | events -> raise_s [%message "Expected rejection then cast" (events : Event.t list)]
  in
  let tracker = Event.Deed_tracker.create () in
  [%test_eq: int * Table_talk.Public_deed.t list]
    (Ids.Event_seq.to_int cutoff, [])
    (Event.Deed_tracker.advance tracker initial);
  let consume = Event.Deed_tracker.advance_new tracker in
  [%test_eq: Table_talk.Public_deed.t list] [] (consume pending);
  I.round_trip_suspension t;
  [%test_eq: Table_talk.Public_deed.t list] [] (consume (since cast_seq));
  settle t;
  let resolved = since cast_seq in
  let history = Cr_engine.events t in
  [%test_eq: Event.t list] (initial @ pending @ resolved) history;
  let deeds = consume resolved in
  let max_seq, expected =
    Event.extract_public_deeds_since ~after_seq:(Ids.Event_seq.to_int cast_seq) history
  in
  [%test_eq: Table_talk.Public_deed.t list] expected deeds;
  [%test_eq: int list]
    (List.init 3 ~f:(fun _ -> Ids.Event_seq.to_int cast_seq))
    (List.map deeds ~f:Table_talk.Public_deed.seq);
  [%test_eq: int * Table_talk.Public_deed.t list]
    (max_seq, [])
    (Event.Deed_tracker.advance tracker history);
  [%test_eq: Event.t list] [] (since (Ids.Event_seq.succ (List.last_exn history).seq));
  Cr_engine.invariant t
;;

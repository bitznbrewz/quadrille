open! Core
open Quadrille_protocol
open Quadrille_rules
open Audit_scenario

let start ?(seed = 103) ?(main = "99 Wastes") seats =
  let deck =
    Quadrille_core.Decklist.of_string ("Commander: Prosper, Tome-Bound\nDeck:\n" ^ main)
    |> Or_error.ok_exn
    |> Deck.of_decklist ~catalog:(force catalog)
    |> Result.ok_or_failwith
  in
  let t =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 103)
      ~seed
      ~opening_mulligans:true
      ~enable_talk:false
      ~decks:(List.map seats ~f:(fun seat -> seat, deck))
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t true;
  I.check_hidden_info_invariant t;
  t
;;

let keep_all t =
  List.iter (I.seats t) ~f:(fun seat ->
    act t seat (Choose_option_indices [ 0 ]);
    I.set_hold_priority t seat true)
;;

let after_upkeep t =
  match until t (fun () -> not (Phase.equal (I.phase t) Upkeep)) with
  | seat, Priority choices ->
    [%test_eq: Seat.t] (I.active_seat t) seat;
    choices
  | _, prompt ->
    raise_s
      [%message "Expected first post-upkeep priority" (prompt : Action.Prompt_kind.t)]
;;

let%test_unit "CR 103.8a. A duel skips the starter's entire first draw step" =
  let t = start ~seed:4 ~main:"98 Wastes\n1 Pact of the Titan" [ Seat_1; Seat_3 ] in
  keep_all t;
  let pact =
    List.find_exn (I.hand t Seat_1) ~f:(fun c ->
      String.equal c.oracle.name "Pact of the Titan")
  in
  let choices = after_upkeep t in
  assert (Option.is_some (cast_index choices pact));
  cast t Seat_1 pact;
  [%test_eq: Phase.t] Precombat_main (I.phase t);
  [%test_eq: int] 6 (List.length (I.hand t Seat_1));
  [%test_eq: int] 1 (List.length (I.stack_entries t));
  assert (
    not
      (List.exists (Cr_engine.events t) ~f:(fun ev ->
         match ev.payload with
         | Phase_changed { phase = Draw; _ } -> true
         | _ -> false)));
  I.check_hidden_info_invariant t
;;

let%test_unit "CR 103.8a,c and 800.7. Howling Mine triggers only in an actual draw step" =
  List.iter
    [ [ Seat.Seat_0; Seat_3 ]; [ Seat_1; Seat_2; Seat_3 ]; Seat.all ]
    ~f:(fun seats ->
      let t = start seats in
      keep_all t;
      let starter = List.hd_exn seats in
      let duel = List.length seats = 2 in
      ignore
        (I.put_on_battlefield t ~owner:starter (card "Howling Mine")
         : Cr_types.Cr_object.t);
      ignore (after_upkeep t : Action.Legal_choice.t list);
      [%test_eq: string list]
        (if duel then [] else [ "Howling Mine draw" ])
        (I.stack_labels t);
      [%test_eq: Phase.t] (if duel then Precombat_main else Draw) (I.phase t);
      settle t;
      [%test_eq: int] (if duel then 7 else 9) (List.length (I.hand t starter));
      I.check_hidden_info_invariant t)
;;

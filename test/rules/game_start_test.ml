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
      String.equal (Cr_types.Cr_object.physical_name c) "Pact of the Titan")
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

let ids objects = List.map objects ~f:(fun (o : Cr_types.Cr_object.t) -> o.id)
let choose t seat indices = act t seat (Choose_option_indices indices)

let reject t seat indices =
  let prompts = List.map (I.seats t) ~f:(I.opening_prompt t) in
  let cards () =
    List.map (I.seats t) ~f:(fun s -> ids (I.hand t s), ids (I.library t s))
  in
  let before = cards () in
  assert (Result.is_error (Cr_engine.apply_action t seat (Choose_option_indices indices)));
  [%test_eq: I.Opening_prompt.t option list]
    prompts
    (List.map (I.seats t) ~f:(I.opening_prompt t));
  [%test_eq: (Ids.Card_instance_id.t list * Ids.Card_instance_id.t list) list]
    before
    (cards ());
  I.check_hidden_info_invariant t
;;

let%test_unit "CR 103.5. In a duel only the starter declares first and nobody redraws \
               early"
  =
  let t = start [ Seat_1; Seat_3 ] in
  let before seat = ids (I.hand t seat) in
  let h1 = before Seat_1
  and h3 = before Seat_3 in
  reject t Seat_3 [ 1 ];
  choose t Seat_1 [ 1 ];
  [%test_eq: Ids.Card_instance_id.t list] h1 (before Seat_1);
  reject t Seat_1 [ 1 ];
  choose t Seat_3 [ 1 ];
  assert (not (List.equal Ids.Card_instance_id.equal h1 (before Seat_1)));
  assert (not (List.equal Ids.Card_instance_id.equal h3 (before Seat_3)));
  let a = before Seat_1
  and b = before Seat_3 in
  choose t Seat_3 [ 4 ];
  assert (Option.is_none (I.opening_prompt t Seat_3));
  [%test_eq: Ids.Card_instance_id.t list] b (before Seat_3);
  reject t Seat_3 [ 0 ];
  choose t Seat_1 [ 2 ];
  List.iter
    [ Seat.Seat_1, a, 2; Seat_3, b, 4 ]
    ~f:(fun (seat, hand, index) ->
      [%test_eq: Ids.Card_instance_id.t]
        (List.nth_exn hand index)
        (List.last_exn (I.library t seat)).id;
      [%test_eq: int] 6 (List.length (I.hand t seat)));
  choose t Seat_1 [ 0 ];
  choose t Seat_3 [ 0 ];
  assert (List.is_empty (I.mulligan_status t));
  I.check_hidden_info_invariant t
;;

let%test_unit "CR 103.5, 800.6. Players may mulligan to zero and cannot go further" =
  List.iter
    [ [ Seat.Seat_0; Seat_2 ]; [ Seat_0; Seat_1; Seat_3 ]; Seat.all ]
    ~f:(fun seats ->
      let t = start seats in
      let free = if List.length seats > 2 then 1 else 0 in
      for n = 1 to 7 + free do
        choose t Seat_0 [ 1 ];
        if n = 1 then List.iter (List.tl_exn seats) ~f:(fun s -> choose t s [ 0 ]);
        let count = n - free in
        if count > 0
        then (
          let indices = List.init count ~f:(fun i -> 6 - i) in
          let hand = ids (I.hand t Seat_0) in
          choose t Seat_0 indices;
          let library = ids (I.library t Seat_0) in
          [%test_eq: Ids.Card_instance_id.t list]
            (List.map indices ~f:(List.nth_exn hand))
            (List.drop library (List.length library - count)));
        [%test_eq: int] (7 - count) (List.length (I.hand t Seat_0))
      done;
      reject t Seat_0 [ 1 ];
      choose t Seat_0 [ 0 ];
      [%test_eq: int] 99 (List.length (I.library t Seat_0));
      assert (List.is_empty (I.mulligan_status t));
      I.check_hidden_info_invariant t)
;;

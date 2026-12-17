open! Core
open Quadrille_protocol
open Quadrille_rules
open Audit_scenario

let start ~tithe ~life =
  let t = engine ~phase:(if tithe then Draw else Untap) () in
  I.set_life t Seat_0 life;
  let put ?(tapped = false) ?(owner = Seat.Seat_0) name =
    I.put_on_battlefield t ~owner ~tapped (from_catalog name)
  in
  let source =
    if tithe
    then put ~owner:Seat_1 "Smothering Tithe"
    else put ~tapped:true "Key to the City"
  in
  let lands = List.map [ "Fiery Islet"; "Sunbaked Canyon" ] ~f:(fun name -> put name) in
  let opening = List.length (I.hand t Seat_0) in
  let prompt =
    until t (fun () ->
      List.is_empty (I.stack_entries t)
      &&
      if tithe
      then List.length (I.hand t Seat_0) > opening
      else Phase.equal (I.phase t) Upkeep)
  in
  assert (not source.tapped);
  t, prompt, lands, opening
;;

let check_payment ~tithe ~life ~pay =
  let t, prompt, lands, before = start ~tithe ~life in
  let submit seat index =
    Cr_engine.apply_action t seat (Choose_option_indices [ index ])
  in
  let check_untapped () =
    List.iter lands ~f:(fun o -> assert (not o.tapped));
    [%test_eq: int] life (I.life t Seat_0)
  in
  check_untapped ();
  let offered =
    match prompt with
    | Seat_0, Choose_options { options; min_choices = 1; max_choices = 1; _ } ->
      let index label =
        List.find_mapi_exn options ~f:(fun i text ->
          Option.some_if (String.is_prefix text ~prefix:label) i)
      in
      let choice = index (if pay then "Pay" else "Decline") in
      assert (Result.is_error (submit Seat_1 choice));
      assert (Result.is_error (submit Seat_0 2));
      [%test_eq: Seat.t * Action.Prompt_kind.t] prompt (decision t);
      check_untapped ();
      submit Seat_0 choice |> Result.ok_or_failwith;
      true
    | Seat_0, Priority _ -> false
    | _ -> failwith "Expected priority or a payment decision for seat 0"
  in
  [%test_eq: bool] (life >= 2) offered;
  settle t;
  let paid = offered && pay in
  [%test_eq: int] (life - if paid then 2 else 0) (I.life t Seat_0);
  List.iter lands ~f:(fun o -> assert (Bool.equal paid o.tapped));
  [%test_eq: int] (before + Bool.to_int (tithe || paid)) (List.length (I.hand t Seat_0));
  let treasure =
    List.count (I.battlefield t) ~f:(fun o ->
      o.is_token && Seat.equal o.controller Seat_1)
  in
  [%test_eq: int] (Bool.to_int (tithe && not paid)) treasure;
  I.check_hidden_info_invariant t
;;

let%test_unit "CR 119.4, 608.2d. A Tithe payer must have enough life for both land \
               activations"
  =
  List.iter [ 1; 3 ] ~f:(fun life ->
    List.iter [ false; true ] ~f:(fun pay -> check_payment ~tithe:true ~life ~pay))
;;

let%test_unit "CR 119.4, 608.2d. Key's controller can decline or pay only with legal mana"
  =
  List.iter [ 1; 3 ] ~f:(fun life ->
    List.iter [ false; true ] ~f:(fun pay -> check_payment ~tithe:false ~life ~pay))
;;

let%test_unit "CR 734.1. An impossible payment is not silently changed to a decline" =
  List.iter [ true; false ] ~f:(fun tithe ->
    let t, p, lands, _ = start ~tithe ~life:3 in
    (* Force a change between enumeration and submission to test defensive revalidation. A
       real payment prompt gives no intervening priority. *)
    I.set_life t Seat_0 1;
    let a = Action.Choose_option_indices [ (if tithe then 1 else 0) ] in
    assert (Result.is_error (Cr_engine.apply_action t Seat_0 a));
    [%test_eq: Seat.t * Action.Prompt_kind.t] p (decision t);
    List.iter lands ~f:(fun o -> assert (not o.tapped));
    act t Seat_0 (Choose_option_indices [ (if tithe then 0 else 1) ]);
    settle t;
    [%test_eq: int] 1 (I.life t Seat_0);
    [%test_eq: int]
      (Bool.to_int tithe)
      (List.count (I.battlefield t) ~f:(fun o -> o.is_token)))
;;

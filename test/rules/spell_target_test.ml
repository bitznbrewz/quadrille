open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Cr_rules_test
open Activation_test

let summary t name =
  Cr_engine.events t
  |> List.filter_map ~f:(fun (e : Event.t) ->
    match e.payload with
    | Stack_resolved { card_name; effect_summary; _ } when String.equal card_name name ->
      Some effect_summary
    | _ -> None)
  |> List.last_exn
;;

let fizzled t name = String.equal (summary t name) "No legal targets remain"

let%test_unit "Role Reversal loses both targets during payment" =
  let t, tokens = Cast_payment_test.with_treasures 2 in
  let first = List.hd_exn tokens in
  let spell =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Sorcery ] ~colored:[ U; U; R ] "Role Reversal")
  in
  I.add_mana t Seat_0 (Color U) 1;
  activate t ~target:(Permanent first.id) spell "Role Reversal";
  choose t [ "Treasure" ];
  assert (List.for_all tokens ~f:(fun o -> Zone.equal o.zone Outside_game));
  I.resolve_all_stack t;
  assert (Zone.equal spell.zone Graveyard && fizzled t "Role Reversal")
;;

module Response = struct
  type t =
    | Remains
    | Dies
    | Phases_out
    | Returns
  [@@deriving equal, enumerate, sexp_of]

  let apply (o : Cr_object.t) = function
    | Remains -> ()
    | Dies -> o.damage_marked <- 100
    | Phases_out -> o.phased_out <- true
    | Returns ->
      (* Model the new battlefield object left by a blink. *)
      Cr_object.reset_for_zone_change
        o
        ~new_zone:Battlefield
        ~new_timestamp:(o.timestamp + 1)
  ;;
end

let each_pair f =
  List.iter (List.cartesian_product Response.all Response.all) ~f:(fun (a, b) ->
    let t = setup () in
    let left = creature t "Left" 2 in
    let right = creature t "Right" 2 in
    let respond () =
      Response.apply left a;
      Response.apply right b;
      I.run_sbas_and_flush_triggers t;
      if Response.equal a Dies && Response.equal b Dies then order_graveyard t Seat_0 2;
      I.resolve_all_stack t;
      Cr_engine.invariant t
    in
    let live = Response.equal Response.Remains in
    try f t left right respond (live a) (live b) with
    | exn ->
      raise_s [%message "Target pair" (a : Response.t) (b : Response.t) (exn : exn)])
;;

let instant t name = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] name)

let%test_unit "Untimely Malfunction resolves only on surviving creature targets" =
  each_pair (fun t left right respond first second ->
    let name = "Untimely Malfunction" in
    activate t (instant t name) name;
    choose t [ "can't block" ];
    choose t [ "Left"; "Right" ];
    respond ();
    [%test_eq: bool] (fizzled t name) (not (first || second));
    [%test_eq: bool] (Option.exists (I.evaluated_object t left.id) ~f:(fun ev -> ev.cant_block)) first;
    [%test_eq: bool] (Option.exists (I.evaluated_object t right.id) ~f:(fun ev -> ev.cant_block)) second)
;;

let%test_unit "Losing either half of Forked Bolt never reallocates its point of damage" =
  each_pair (fun t left right respond first second ->
    let name = "Forked Bolt" in
    activate t ~target:(Permanent left.id) (Card_choice_test.card t name) name;
    choose t [ "Split with Right" ];
    respond ();
    [%test_eq: bool] (fizzled t name) (not (first || second));
    [%test_eq: int] left.damage_marked (Bool.to_int first);
    [%test_eq: int] right.damage_marked (Bool.to_int second))
;;

let%test_unit "Clever Concealment permits zero targets and rechecks every nonland target" =
  List.iter
    [ []; [ "Left" ]; [ "Left"; "Right" ] ]
    ~f:(fun names ->
      let t = setup () in
      let left = creature t "Left" 2
      and right = creature t "Right" 2 in
      let name = "Clever Concealment" in
      activate t (instant t name) name;
      choose t names;
      let item = List.hd_exn (I.stack_entries t) in
      assert (Bool.equal (Option.is_some item.target) (not (List.is_empty names)));
      left.copy_of <- Some (Printed_characteristics.of_oracle (mk_card ~types:[ Land ] "Island"));
      I.resolve_all_stack t;
      [%test_eq: bool] (fizzled t name) (List.length names = 1);
      assert (not left.phased_out);
      [%test_eq: bool] right.phased_out (List.length names = 2))
;;

module Concealment = struct
  type t =
    | Unchosen
    | Legal
    | Becomes_land
    | Donated
    | Blinks
  [@@deriving equal, enumerate, sexp_of]

  let gen =
    let open Quickcheck.Generator.Let_syntax in
    let%bind n = Int.gen_incl 0 8 in
    Quickcheck.Generator.list_with_length n (Quickcheck.Generator.of_list all)
  ;;

  (* Rebuild the announcement from the shortened list so shrinking never produces dangling
     IDs or an impossible index in the choice prompt. *)
  let shrinker : t list Quickcheck.Shrinker.t =
    List.quickcheck_shrinker (Quickcheck.Shrinker.empty ())
  ;;
end

let%test_unit "Clever Concealment phases exactly the surviving subset of any target list" =
  let open Concealment in
  Quickcheck.test
    gen
    ~shrinker
    ~trials:80
    ~seed:(`Deterministic "phase subset")
    ~sexp_of:[%sexp_of: t list]
    ~f:(fun changes ->
      let game = setup () in
      let untouched = creature game "Unselected" 2 in
      let objects =
        List.mapi changes ~f:(fun i change ->
          creature game (sprintf "Candidate-%d" i) 2, change)
      in
      let names =
        List.filter_map objects ~f:(fun (o, change) ->
          Option.some_if (not (equal change Unchosen)) (Cr_object.physical_name o))
      in
      let name = "Clever Concealment" in
      activate game (instant game name) name;
      choose game names;
      List.iteri objects ~f:(fun i (o, change) ->
        match change with
        | Unchosen | Legal -> ()
        | Becomes_land -> o.copy_of <- Some (Printed_characteristics.of_oracle (mk_card ~types:[ Land ] "Island"))
        | Blinks -> Response.apply o Returns
        | Donated ->
          I.add_continuous_effect
            game
            { id = 9000 + i
            ; source_id = Some o.id
            ; source_controller = Seat_0
            ; timestamp = 9000 + i
            ; duration = Permanent_indefinite
            ; filter = Specific o.id
            ; modification = Set_controller Seat_1
            ; from_static_ability = false
            });
      I.resolve_all_stack game;
      Cr_engine.invariant game;
      [%test_eq: bool]
        (fizzled game name)
        (not (List.is_empty names || List.mem changes Legal ~equal));
      assert (not untouched.phased_out);
      List.iter objects ~f:(fun (o, change) ->
        [%test_eq: bool] o.phased_out (equal change Legal)))
;;

let%test_unit "Harmless Offering uses separate restrictions on its permanent and opponent"
  =
  List.iter [ true; false ] ~f:(fun remove_permanent ->
    let t = setup () in
    let o = creature t "Gift" 2 in
    let name = "Harmless Offering" in
    activate t ~target:(Permanent o.id) (Card_choice_test.card t name) name;
    choose t [ Seat.to_string Seat_1 ];
    if remove_permanent then o.damage_marked <- 3;
    I.set_life t Seat_1 0;
    I.run_sbas_and_flush_triggers t;
    I.resolve_all_stack t;
    [%test_eq: bool] (fizzled t name) remove_permanent;
    assert (Seat.equal o.controller Seat_0))
;;

let%test_unit "A promised gift still counts when its recipient leaves before resolution" =
  let t = setup () in
  let recipient = creature t "Protected" 2 in
  let name = "Dawn's Truce" in
  activate t (instant t name) name;
  choose t [ Seat.to_string Seat_1 ];
  I.set_life t Seat_1 0;
  I.run_sbas_and_flush_triggers t;
  I.resolve_all_stack t;
  assert (not (fizzled t name));
  assert (Evaluated_characteristics.has_keyword (eval t recipient) Indestructible);
  assert (List.is_empty (I.hand t Seat_1))
;;

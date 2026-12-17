open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let with_sources f = List.iter [ "Fellwar Stone"; "Exotic Orchard" ] ~f

let play_land t seat land_name =
  let obj = I.put_in_hand t ~owner:seat (card land_name) in
  let index =
    Cr_rules_test.find_choice_idx (priority t seat) ~f:(function
      | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id obj.id
      | _ -> false)
    |> Option.value_exn
  in
  act t seat (Choose_legal_index { index; mana_constraint = None });
  [%test_eq: Zone.t] Battlefield obj.zone;
  obj
;;

let check_payment t (source : Cr_object.t) ~black =
  let seat = source.controller in
  let blue_spell = I.put_in_hand t ~owner:seat (card "Opt") in
  let black_spell =
    I.put_in_hand
      t
      ~owner:seat
      (if Seat.equal (I.active_seat t) seat
       then card "Bloodchief Ascension"
       else Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ B ] "Black instant")
  in
  let choices = priority t seat in
  let legal, illegal =
    if black then black_spell, blue_spell else blue_spell, black_spell
  in
  [%test_eq: int option] None (cast_index choices illegal);
  cast t seat legal;
  assert source.tapped;
  [%test_eq: Zone.t] Hand illegal.zone;
  [%test_eq: Zone.t] Stack legal.zone;
  [%test_eq: Card.Color.t list] [ (if black then B else U) ] legal.mana_spent_colors
;;

let%test_unit "CR 106.7: River's current output, even when tapped or another player \
               played a land"
  =
  with_sources (fun name ->
    List.iter
      [ "River of Tears", false; "Island", false; "Swamp", true ]
      ~f:(fun (land_name, black) ->
        let t = engine ~active:Seat_1 () in
        ignore (I.put_on_battlefield t ~owner:Seat_3 (card land_name) : Cr_object.t);
        let source = I.put_on_battlefield t ~owner:Seat_1 (card name) in
        check_payment t source ~black);
    let t = engine ~active:Seat_1 () in
    ignore
      (I.put_on_battlefield t ~owner:Seat_3 ~tapped:true (card "River of Tears")
       : Cr_object.t);
    let source = I.put_on_battlefield t ~owner:Seat_1 (card name) in
    let plains = play_land t Seat_1 "Plains" in
    plains.tapped <- true;
    check_payment t source ~black:false)
;;

let%test_unit "CR 106.7: the River controller playing River itself switches both \
               consumers to black"
  =
  with_sources (fun name ->
    let t = engine ~active:Seat_3 () in
    let source = I.put_on_battlefield t ~owner:Seat_1 (card name) in
    ignore (play_land t Seat_3 "River of Tears" : Cr_object.t);
    List.iter [ Seat.Seat_3; Seat_0 ] ~f:(fun seat ->
      ignore (priority t seat : Action.Legal_choice.t list);
      pass t seat);
    check_payment t source ~black:true)
;;

let%test_unit "River of Tears itself follows the same replacement on its controller's \
               turn"
  =
  let t = engine ~active:Seat_1 () in
  let river = play_land t Seat_1 "River of Tears" in
  check_payment t river ~black:true
;;

let%test_unit "CR 106.7: mutually dependent Orchards need an independent land color" =
  with_sources (fun name ->
    List.iter [ false; true ] ~f:(fun island ->
      let t = engine ~active:Seat_1 () in
      let source = I.put_on_battlefield t ~owner:Seat_1 (card name) in
      ignore (I.put_on_battlefield t ~owner:Seat_3 (card "Exotic Orchard") : Cr_object.t);
      if island
      then (
        ignore
          (I.put_on_battlefield t ~owner:Seat_1 ~tapped:true (card "Island")
           : Cr_object.t);
        check_payment t source ~black:false)
      else (
        let opt = I.put_in_hand t ~owner:Seat_1 (card "Opt") in
        [%test_eq: int option] None (cast_index (priority t Seat_1) opt);
        [%test_eq: int] 0 (I.open_mana_sources t Seat_1))))
;;

let%test_unit "CR 106.7: reserving a nonexistent color fails even with enough total mana" =
  with_sources (fun name ->
    let t = engine ~active:Seat_1 () in
    let source = I.put_on_battlefield t ~owner:Seat_1 (card name) in
    ignore
      (I.put_on_battlefield t ~owner:Seat_1 ~tapped:true (card "Swamp") : Cr_object.t);
    ignore (I.put_on_battlefield t ~owner:Seat_3 (card "River of Tears") : Cr_object.t);
    I.add_mana t Seat_1 (Color U) 1;
    let opt = I.put_in_hand t ~owner:Seat_1 (card "Opt") in
    let choices = priority t Seat_1 in
    let index = cast_index choices opt |> Option.value_exn in
    let pay color =
      Cr_engine.apply_action
        t
        Seat_1
        (Choose_legal_index { index; mana_constraint = Some { leave_open = [ color ] } })
    in
    assert (Result.is_error (pay B));
    [%test_eq: Action.Legal_choice.t list] choices (priority t Seat_1);
    assert (
      (not source.tapped) && Zone.equal opt.zone Hand && (I.mana_pool t Seat_1).u = 1);
    pay U |> Result.ok_or_failwith;
    assert (
      (not source.tapped) && Zone.equal opt.zone Stack && (I.mana_pool t Seat_1).u = 0))
;;

let%test_unit "CR 106.7: an activation restriction does not change the colors of Tainted \
               Isle"
  =
  with_sources (fun name ->
    let t = engine ~active:Seat_1 () in
    ignore (I.put_on_battlefield t ~owner:Seat_1 (card name) : Cr_object.t);
    ignore (I.put_on_battlefield t ~owner:Seat_3 (card "Tainted Isle") : Cr_object.t);
    let black = I.put_in_hand t ~owner:Seat_1 (card "Bloodchief Ascension") in
    let blue = I.put_in_hand t ~owner:Seat_1 (card "Opt") in
    let choices = priority t Seat_1 in
    List.iter [ black; blue ] ~f:(fun spell ->
      assert (Option.is_some (cast_index choices spell))))
;;

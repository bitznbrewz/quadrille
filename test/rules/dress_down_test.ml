open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let prepare t =
  I.add_mana t Seat_0 (Color U) 2;
  I.put_in_hand t ~owner:Seat_0 (from_catalog "Dress Down")
;;

let at_priority t stop =
  match until t stop with
  | _, Priority _ -> ()
  | _, prompt -> raise_s [%message "Expected priority" (prompt : Action.Prompt_kind.t)]
;;

let trigger t (dress : Cr_object.t) name =
  [%test_eq: string list] [ name ] (I.stack_labels t);
  let item = List.hd_exn (I.stack_entries t) in
  [%test_eq: Ids.Card_instance_id.t] dress.id item.source_card_id;
  [%test_eq: Seat.t] Seat_0 item.controller
;;

let enter t (dress : Cr_object.t) =
  cast t Seat_0 dress;
  at_priority t (fun () -> Zone.equal dress.zone Battlefield);
  trigger t dress "Dress Down — draw"
;;

let end_step t (dress : Cr_object.t) ~active =
  at_priority t (fun () ->
    Seat.equal (I.active_seat t) active && Phase.equal (I.phase t) End_step);
  [%test_eq: Zone.t] Battlefield dress.zone;
  trigger t dress "Dress Down — sacrifice"
;;

let suppressed t (obj : Cr_object.t) =
  let ev = I.evaluated_object t obj.id |> Option.value_exn in
  ev.abilities_removed && List.is_empty ev.keywords
;;

let%test_unit "Dress Down draws on resolution, suppresses existing and entering \
               creatures until sacrificed"
  =
  let t = engine ~phase:Postcombat_main () in
  let warden = I.put_on_battlefield t ~owner:Seat_0 (card "Soul Warden") in
  let strix = I.put_in_hand t ~owner:Seat_0 (card "Baleful Strix") in
  I.add_mana t Seat_0 (Color U) 1;
  I.add_mana t Seat_0 (Color B) 1;
  let dress = prepare t in
  let top = List.hd_exn (I.library t Seat_0) in
  let hand () = List.length (I.hand t Seat_0) in
  let before = hand () in
  enter t dress;
  [%test_eq: int] (before - 1) (hand ());
  assert (suppressed t warden && Zone.equal top.zone Library);
  settle t;
  [%test_eq: int] before (hand ());
  [%test_eq: Zone.t] Hand top.zone;
  cast t Seat_0 strix;
  at_priority t (fun () -> Zone.equal strix.zone Battlefield);
  assert (suppressed t strix && List.is_empty (I.stack_entries t));
  [%test_eq: int] 40 (I.life t Seat_0);
  end_step t dress ~active:Seat_0;
  assert (suppressed t strix && suppressed t warden);
  settle t;
  [%test_eq: Zone.t] Graveyard dress.zone;
  assert (not (suppressed t warden));
  let restored = I.evaluated_object t strix.id |> Option.value_exn in
  assert (Evaluated_characteristics.has_keyword restored Flying);
  assert (Evaluated_characteristics.has_keyword restored Deathtouch);
  [%test_eq: int] (before - 1) (hand ())
;;

let%test_unit "CR 513.2: flashing in Dress Down during an opponent's end step waits for \
               the next end step"
  =
  let t = engine ~active:Seat_1 ~phase:End_step () in
  let dress = prepare t in
  at_priority t (fun () -> Seat.equal (I.priority_seat t) Seat_0);
  enter t dress;
  settle t;
  [%test_eq: Phase.t] End_step (I.phase t);
  [%test_eq: Zone.t] Battlefield dress.zone;
  end_step t dress ~active:Seat_2;
  [%test_eq: Seat.t] Seat_2 (I.active_seat t);
  settle t;
  [%test_eq: Zone.t] Graveyard dress.zone
;;

let bounce t (dress : Cr_object.t) rift =
  I.add_mana t Seat_1 (Color U) 2;
  pass t Seat_0;
  cast t Seat_1 rift ~target:(Permanent dress.id);
  at_priority t (fun () -> Zone.equal dress.zone Hand)
;;

let%test_unit "CR 113.7a: returning Dress Down in response restores abilities without \
               stopping the draw"
  =
  let t = engine ~phase:Postcombat_main () in
  let strix = I.put_on_battlefield t ~owner:Seat_1 (card "Baleful Strix") in
  let rift = I.put_in_hand t ~owner:Seat_1 (card "Cyclonic Rift") in
  let dress = prepare t in
  let top = List.hd_exn (I.library t Seat_0) in
  enter t dress;
  assert (suppressed t strix);
  bounce t dress rift;
  assert (not (suppressed t strix));
  trigger t dress "Dress Down — draw";
  settle t;
  [%test_eq: Zone.t] Hand top.zone;
  at_priority t (fun () -> Phase.equal (I.phase t) End_step);
  [%test_eq: string list] [] (I.stack_labels t)
;;

let%test_unit "CR 400.7: a pending sacrifice cannot affect a recast Dress Down" =
  let t = engine ~phase:Postcombat_main () in
  let rift = I.put_in_hand t ~owner:Seat_1 (card "Cyclonic Rift") in
  let dress = prepare t in
  enter t dress;
  settle t;
  end_step t dress ~active:Seat_0;
  I.add_mana t Seat_0 (Color U) 2;
  bounce t dress rift;
  trigger t dress "Dress Down — sacrifice";
  cast t Seat_0 dress;
  settle t;
  [%test_eq: Zone.t] Battlefield dress.zone
;;

let%test_unit "CR 701.21a: a controller cannot sacrifice a Dress Down they gave away in \
               response"
  =
  let t = engine ~phase:Postcombat_main () in
  let dress = prepare t in
  enter t dress;
  settle t;
  end_step t dress ~active:Seat_0;
  Control_elim_test.grant t dress Seat_1;
  settle t;
  [%test_eq: Zone.t] Battlefield dress.zone;
  [%test_eq: Seat.t] Seat_1 (I.evaluated_object t dress.id |> Option.value_exn).controller
;;

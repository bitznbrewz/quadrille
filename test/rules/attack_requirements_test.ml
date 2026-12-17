open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let put ?(owner = Seat.Seat_0) t name = I.put_on_battlefield t ~owner (from_catalog name)

let prompt t seat =
  I.set_phase t ~active:seat Declare_attackers;
  match decision t with
  | actual, (Declare_attackers _ as p) when Seat.equal seat actual -> p
  | _ -> failwith "Missing attacker declaration"
;;

let attack (o : Cr_object.t) defender =
  Action.Declare_attackers [ { attacker = o.id; defender } ]
;;

let reject t p action =
  assert (Result.is_error (Cr_engine.apply_action t Seat_0 action));
  [%test_eq: Seat.t * Action.Prompt_kind.t] (Seat_0, p) (decision t);
  assert (List.is_empty (I.combat_attackers t));
  assert (
    not
      (List.exists (Cr_engine.events t) ~f:(fun e ->
         match e.payload with
         | Combat_declared { attacker_seat = Seat_0; _ } -> true
         | _ -> false)))
;;

let%test_unit "CR 508.1d, 734.1. Repeated illegal declarations never select a defender" =
  List.iter [ false; true ] ~f:(fun use_fallback ->
    let t = engine () in
    let ruric = put t "Ruric Thar, the Unbowed" in
    let p = prompt t Seat_0 in
    let fallback = Cr_engine.fallback_action t p in
    [%test_eq: Action.t] (attack ruric Seat_1) fallback;
    for _ = 1 to 6 do
      reject t p (Declare_attackers []);
      assert (not ruric.tapped)
    done;
    let defender = if use_fallback then Seat.Seat_1 else Seat_3 in
    act t Seat_0 (if use_fallback then fallback else attack ruric defender);
    [%test_eq: (Ids.Card_instance_id.t * Seat.t) list]
      [ ruric.id, defender ]
      (I.combat_attackers t);
    I.check_hidden_info_invariant t)
;;

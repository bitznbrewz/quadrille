open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let put ?(owner = Seat.Seat_0) t name =
  ignore (I.put_on_battlefield t ~owner (from_catalog name) : Cr_object.t)
;;

let projected t expected =
  [%test_eq: int] expected (I.open_mana_sources t Seat_0);
  List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun observer ->
    let view = Cr_engine.project_for_seat t observer in
    let p = List.find_exn view.players ~f:(fun player -> Seat.equal player.seat Seat_0) in
    [%test_eq: int] expected p.open_mana_sources)
;;

(* Compare both public views with legal casts and the result of actually spending the
   maximum. These boards have no life costs or reductions. *)
let check t expected =
  let spells =
    List.init
      (Int.max 4 (expected + 1))
      ~f:(fun i ->
        let generic = i + 1 in
        let spell =
          I.put_in_hand
            t
            ~owner:Seat_0
            (Cr_rules_test.mk_card ~types:[ Instant ] ~generic (sprintf "Pay %d" generic))
        in
        generic, spell)
  in
  let choices = priority t Seat_0 in
  List.iter spells ~f:(fun (generic, spell) ->
    [%test_eq: bool] (generic <= expected) (Option.is_some (cast_index choices spell)));
  projected t expected;
  if expected > 0
  then (
    cast t Seat_0 (List.Assoc.find_exn spells expected ~equal:Int.equal);
    projected t 0)
;;

let urza = "Urza, Lord High Artificer"

let%test_unit "CR 118.10. A Signet taps for Urza or adds one net mana, even with a \
               starting pool"
  =
  List.iter [ false; true ] ~f:(fun has_urza ->
    for seed = 0 to 2 do
      let t = engine () in
      if has_urza then put t urza;
      put t "Azorius Signet";
      I.add_mana t Seat_0 Colorless seed;
      check t (if has_urza || seed > 0 then seed + 1 else 0)
    done)
;;

let%test_unit "CR 305.6. Darkwater Catacombs can tap as a Swamp or use its printed \
               ability"
  =
  List.iter [ false; true ] ~f:(fun swamp ->
    let t = engine () in
    if swamp then put ~owner:Seat_1 t "Urborg, Tomb of Yawgmoth";
    put t "Darkwater Catacombs";
    put t "Ferrous Lake";
    check t (if swamp then 2 else 0))
;;

let%test_unit "The first direct tap can start a chain of Signets" =
  List.iter [ false; true ] ~f:(fun has_urza ->
    let t = engine () in
    if has_urza then put t urza;
    List.iter [ "Azorius Signet"; "Dimir Signet"; "Darkwater Catacombs" ] ~f:(put t);
    check t (if has_urza then 3 else 0))
;;

let%test_unit "Sunken Ruins provides its colorless tap or a net one from filtering" =
  let t = engine () in
  List.iter [ "Sunken Ruins"; "Azorius Signet"; "Dimir Signet" ] ~f:(put t);
  check t 3
;;

let%test_unit "Sol Ring's two mana remain available alongside Urza and the Signet" =
  let t = engine () in
  List.iter [ urza; "Sol Ring"; "Azorius Signet"; "Sunken Ruins" ] ~f:(put t);
  check t 4
;;

let%test_unit "Counters can supply a Signet independently of a tap" =
  let t = engine () in
  let kin = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Runaway Steam-Kin") in
  Cr_object.add_counters kin Plus_one 6;
  put t "Azorius Signet";
  check t 7;
  assert (not kin.tapped);
  [%test_eq: int] 0 (Cr_object.counter_count kin Plus_one)
;;

open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test

(* Scene of the Crime ba11a517-1dbd-4797-9f5e-46ce0f6c77c0 *)
let scene = "Scene of the Crime"

let spell t color =
  I.put_in_hand
    t
    ~owner:Seat_0
    (Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ color ] "One mana")
;;

let%test_unit "CR 106.7. A tapped Scene with no creature can still produce all five \
               colors for other cards"
  =
  List.iter [ "Fellwar Stone"; "Exotic Orchard" ] ~f:(fun name ->
    List.iter Card.Color.all ~f:(fun color ->
      let t = engine () in
      let source = I.put_on_battlefield t ~owner:Seat_0 (card name) in
      let tapped = I.put_on_battlefield t ~owner:Seat_1 ~tapped:true (card scene) in
      let one = spell t color in
      [%test_eq: int] 1 (I.open_mana_sources t Seat_0);
      cast t Seat_0 one;
      assert (source.tapped && tapped.tapped);
      [%test_eq: Card.Color.t list] [ color ] one.mana_spent_colors))
;;

let%test_unit "CR 106.7, 305.7. Blood Moon leaves only red. Ability loss and phasing \
               remove the reflected colors"
  =
  let check change expected =
    let t = engine () in
    ignore (I.put_on_battlefield t ~owner:Seat_0 (card "Fellwar Stone") : Cr_object.t);
    let obj = I.put_on_battlefield t ~owner:Seat_1 (from_catalog scene) in
    change t obj;
    let probes = List.map Card.Color.all ~f:(fun color -> color, spell t color) in
    let choices = priority t Seat_0 in
    let actual =
      List.filter_map probes ~f:(fun (color, obj) ->
        Option.some_if (Option.is_some (cast_index choices obj)) color)
    in
    [%test_eq: Card.Color.t list] expected actual
  in
  check
    (fun t _ ->
      ignore
        (I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Blood Moon") : Cr_object.t))
    [ R ];
  check (fun t obj -> Ability_target_test.give t obj Remove_all_abilities) [];
  check (fun _ obj -> obj.phased_out <- true) []
;;

let%test_unit "CR 205.3g, 605.3b. Scene remains a Clue and its own color activation \
               still costs two distinct taps"
  =
  let t = engine () in
  let obj = I.put_on_battlefield t ~owner:Seat_0 (card scene) in
  let helper =
    I.put_on_battlefield
      t
      ~owner:Seat_0
      ~summoning_sick:true
      (from_catalog "Grizzly Bears")
  in
  let label = "Tap a creature" in
  A.activate t obj label;
  A.choose t [ "{G}" ];
  assert (obj.tapped && helper.tapped);
  [%test_eq: int] 1 (I.mana_pool t Seat_0).g;
  assert (List.is_empty (I.stack_entries t));
  let ev = I.evaluated_object t obj.id |> Option.value_exn in
  assert (Evaluated_characteristics.is_artifact ev && Evaluated_characteristics.is_land ev);
  assert (List.mem ev.subtypes Clue ~equal:Subtype.equal);
  Cr_engine.invariant t
;;

let%test_unit "An untapped Scene alone cannot pay colored mana for its controller" =
  let t = engine () in
  let obj = I.put_on_battlefield t ~owner:Seat_0 (card scene) in
  let green = spell t G in
  [%test_eq: int option] None (cast_index (priority t Seat_0) green);
  [%test_eq: int option] None (A.find t obj "Tap a creature");
  [%test_eq: int] 1 (I.open_mana_sources t Seat_0)
;;

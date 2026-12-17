open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

(* Sunken Hollow cd2c90ac-2b04-461c-92f3-939871b6b6a3 *)
let put t name = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name)

let check t ?(name = "Sunken Hollow") ~tapped () =
  let obj = I.put_in_hand t ~owner:Seat_0 (from_catalog name) in
  Deck_card_test.play_land t obj;
  Cr_engine.invariant t;
  [%test_eq: Zone.t] Battlefield obj.zone;
  [%test_eq: bool] tapped obj.tapped
;;

let%test_unit "CR 205.4c, 305.8. Count basic lands, including Wastes, not basic land \
               types"
  =
  List.iter
    [ [], true
    ; [ "Island" ], true
    ; [ "Island"; "Island" ], false
    ; [ "Wastes"; "Wastes" ], false
    ; [ "Snow-Covered Island"; "Snow-Covered Wastes" ], false
    ; [ "Island"; "Watery Grave" ], true
    ; [ "Watery Grave"; "Hallowed Fountain" ], true
    ; [ "Urborg, Tomb of Yawgmoth"; "Command Tower" ], true
    ; [ "Urborg, Tomb of Yawgmoth"; "Island"; "Wastes" ], false
    ]
    ~f:(fun (sources, tapped) ->
      let t = engine () in
      List.iter sources ~f:(fun name -> ignore (put t name : Cr_object.t));
      try check t ~tapped () with
      | exn -> raise_s [%message (sources : string list) (exn : exn)])
;;

let%test_unit "Only basics currently controlled by the entering land's controller count" =
  List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun controller ->
    let t = engine () in
    ignore (put t "Island" : Cr_object.t);
    ignore
      (I.put_on_battlefield
         t
         ~owner:Seat_1
         ~controller
         ~tapped:true
         (from_catalog "Swamp")
       : Cr_object.t);
    check t ~tapped:(Seat.equal controller Seat_1) ())
;;

let%test_unit "CR 205.4b, 305.7. Setting a subtype cannot make a land basic. Losing Land \
               excludes a basic."
  =
  let change name modification ~tapped =
    let t = engine () in
    ignore (put t "Island" : Cr_object.t);
    Ability_target_test.give t (put t name) modification;
    check t ~tapped ()
  in
  change "Command Tower" (Become_basic_land Island) ~tapped:true;
  change "Wastes" (Become_basic_land Swamp) ~tapped:false;
  change
    "Island"
    (Set_types_and_subtypes { types = [ Artifact ]; subtypes = [] })
    ~tapped:true
;;

let%test_unit "CR 707.2. A copied basic retains its supertype through a name change" =
  List.iter [ true; false ] ~f:(fun basic ->
    let t = engine () in
    let initial, copied =
      if basic then "Command Tower", "Island" else "Island", "Command Tower"
    in
    ignore (put t "Island" : Cr_object.t);
    let obj = put t initial in
    Ability_target_test.give t obj (Copy_oracle (from_catalog copied));
    Ability_target_test.give ~slot:1 t obj (Override_name initial);
    check t ~tapped:(not basic) ();
    ignore (put t "Blood Moon" : Cr_object.t);
    let ev = I.evaluated_object t obj.id |> Option.value_exn in
    [%test_eq: bool]
      (not basic)
      (Evaluated_characteristics.has_basic_land_type ev Mountain);
    Cr_engine.invariant t)
;;

let%test_unit "A snow-like name and a nonland called Island do not imply the basic \
               supertype"
  =
  let test card modification =
    let t = engine () in
    ignore (put t "Island" : Cr_object.t);
    let obj = I.put_on_battlefield t ~owner:Seat_0 card in
    Ability_target_test.give t obj modification;
    check t ~tapped:true ()
  in
  test
    (Cr_rules_test.mk_card ~types:[ Land ] "Snow-Covered Command Tower")
    (Add_basic_land_type Island);
  test (Cr_rules_test.mk_card ~types:[ Artifact ] "Island") (Add_type Land)
;;

let%test_unit "CR 305.6, 614.12. A check land asks for a subtype. Blood Moon removes the \
               entry condition"
  =
  List.iter
    [ "Watery Grave", false; "Urborg, Tomb of Yawgmoth", false; "Wastes", true ]
    ~f:(fun (source, tapped) ->
      let t = engine () in
      ignore (put t source : Cr_object.t);
      check t ~name:"Drowned Catacomb" ~tapped ());
  let t = engine () in
  ignore (put t "Blood Moon" : Cr_object.t);
  check t ~tapped:false ()
;;

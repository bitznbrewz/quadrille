open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let put t owner name = I.put_on_battlefield t ~owner (from_catalog name)

let animate t (obj : Cr_object.t) =
  List.iteri
    [ Cr_layers.Modification.Add_type Creature; Set_base_pt (2, 2) ]
    ~f:(fun i modification ->
      I.add_continuous_effect
        t
        { id = 6030 + i
        ; source_id = None
        ; source_controller = Seat_0
        ; timestamp = 6030 + i
        ; duration = Until_end_of_turn
        ; filter = Specific obj.id
        ; modification
        ; from_static_ability = false
        })
;;

let sweep t =
  let spell = I.put_in_hand t ~owner:Seat_0 (from_catalog "Blasphemous Act") in
  I.add_mana t Seat_0 (Color R) 9;
  cast t Seat_0 spell;
  until t (fun () -> Zone.equal spell.zone Graveyard)
;;

let%test_unit "CR 603.6c. An ability watching a graveyard from anywhere sees the final \
               battlefield"
  =
  List.iter [ false; true ] ~f:(fun animated ->
    List.iter [ true; false ] ~f:(fun first ->
      let t = engine () in
      let source () = put t Seat_0 "Bloodchief Ascension" in
      let victim () = put t Seat_1 "Grizzly Bears" in
      let asc, bear =
        if first
        then (
          let src = source () in
          src, victim ())
        else (
          let obj = victim () in
          source (), obj)
      in
      Cr_object.add_counters asc Quest 3;
      if animated then animate t asc;
      (match sweep t with
       | _, Priority _ -> ()
       | _ -> failwith "Unexpected post-sweep prompt");
      [%test_eq: Zone.t] Graveyard bear.zone;
      [%test_eq: Zone.t] (if animated then Graveyard else Battlefield) asc.zone;
      [%test_eq: string list]
        (if animated then [] else [ "Bloodchief drain 2" ])
        (I.stack_labels t);
      if not animated
      then (
        ignore
          (until t (fun () -> List.is_empty (I.stack_entries t))
           : Seat.t * Action.Prompt_kind.t);
        Cr_rules_test.Activation_test.choose t [ "Accept" ]);
      settle t;
      [%test_eq: int] (if animated then 40 else 42) (I.life t Seat_0);
      [%test_eq: int] (if animated then 40 else 38) (I.life t Seat_1)))
;;

let%test_unit "CR 603.2c. A surviving Ascension sees each opponent's card once" =
  let t = engine () in
  let asc = put t Seat_0 "Bloodchief Ascension" in
  Cr_object.add_counters asc Quest 3;
  List.iter [ Seat.Seat_1; Seat_2 ] ~f:(fun s ->
    ignore (put t s "Grizzly Bears" : Cr_object.t));
  ignore (sweep t : Seat.t * Action.Prompt_kind.t);
  Cr_rules_test.order_triggers t Seat_0 2;
  for _ = 1 to 2 do
    ignore
      (until t (fun () -> List.is_empty (I.stack_entries t))
       : Seat.t * Action.Prompt_kind.t);
    Cr_rules_test.Activation_test.choose t [ "Accept" ]
  done;
  settle t;
  List.iter [ Seat.Seat_1; Seat_2 ] ~f:(fun s -> [%test_eq: int] 38 (I.life t s));
  [%test_eq: int] 44 (I.life t Seat_0)
;;

let%test_unit "CR 614.6. A replacement into exile never creates a graveyard arrival" =
  let t = engine () in
  let asc = put t Seat_0 "Bloodchief Ascension" in
  Cr_object.add_counters asc Quest 3;
  let bear = put t Seat_1 "Grizzly Bears" in
  ignore (put t Seat_1 "Rest in Peace" : Cr_object.t);
  let spell = I.put_in_hand t ~owner:Seat_0 (from_catalog "Blasphemous Act") in
  I.add_mana t Seat_0 (Color R) 9;
  cast t Seat_0 spell;
  settle t;
  [%test_eq: Zone.t] Exile bear.zone;
  [%test_eq: int] 40 (I.life t Seat_1)
;;

let starfall t ~gift =
  let spell = I.put_in_hand t ~owner:Seat_0 (from_catalog "Starfall Invocation") in
  I.add_mana t Seat_0 (Color W) 5;
  cast t Seat_0 spell;
  Cr_rules_test.Activation_test.choose t [ (if gift then "Seat_1" else "No gift") ];
  spell
;;

let observe_starfall ~archer ~gift =
  List.iter [ false; true ] ~f:(fun first ->
    let t = engine () in
    let observer () =
      if archer
      then put t Seat_0 "Poison-Tip Archer"
      else (
        let asc = put t Seat_0 "Bloodchief Ascension" in
        Cr_object.add_counters asc Quest 3;
        animate t asc;
        asc)
    in
    let victim () = put t Seat_1 "Grizzly Bears" in
    let source, bear =
      if first
      then (
        let s = observer () in
        s, victim ())
      else (
        let b = victim () in
        observer (), b)
    in
    let spell = starfall t ~gift in
    ignore
      (until t (fun () -> Zone.equal spell.zone Graveyard)
       : Seat.t * Action.Prompt_kind.t);
    List.iter [ source; bear; spell ] ~f:(fun obj ->
      [%test_eq: Zone.t] Graveyard obj.zone);
    [%test_eq: string list]
      (if archer then [ "Poison-Tip Archer" ] else [])
      (I.stack_labels t);
    settle t;
    [%test_eq: int] (if archer then 39 else 40) (I.life t Seat_1);
    [%test_eq: int] 40 (I.life t Seat_0))
;;

let%test_unit "CR 603.10a. A dying Archer sees every other death in Starfall Invocation" =
  observe_starfall ~archer:true ~gift:false
;;

let%test_unit "CR 603.6c. A dying Ascension sees no arrivals with or without a promised \
               gift"
  =
  List.iter [ false; true ] ~f:(fun gift -> observe_starfall ~archer:false ~gift)
;;

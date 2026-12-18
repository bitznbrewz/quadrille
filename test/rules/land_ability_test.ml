open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let apply t (obj : Cr_object.t) ~timestamp id modification =
  I.add_continuous_effect
    t
    { id
    ; source_id = None
    ; source_controller = obj.controller
    ; timestamp
    ; duration = Until_end_of_turn
    ; filter = Specific obj.id
    ; modification
    ; from_static_ability = false
    }
;;

(* Animate a printed land without replacing its original types or text. *)
let animate t (obj : Cr_object.t) =
  let add = apply t obj ~timestamp:(obj.timestamp + 1) in
  add 80001 (Add_type Creature);
  add 80002 (Set_base_pt (1, 1))
;;

let loss_and_restoration ~land_name ~type_change ~subtype ~source =
  let t = engine ~phase:Postcombat_main () in
  let owner = if Option.is_none source then Seat.Seat_0 else Seat_1 in
  let obj = I.put_on_battlefield t ~owner (from_catalog land_name) in
  animate t obj;
  let payer =
    Option.value_map source ~default:obj ~f:(fun name ->
      I.put_on_battlefield t ~owner:Seat_0 (card name))
  in
  let dress = I.put_on_battlefield t ~owner:Seat_2 (from_catalog "Dress Down") in
  (* Even a later land type change applies before layer 6. Keep Urborg on the payer's side
     and tapped so it cannot supply or reflect mana. *)
  Option.iter type_change ~f:(fun name ->
    ignore
      (I.put_on_battlefield t ~owner:Seat_0 ~tapped:true (from_catalog name)
       : Cr_object.t));
  let color = Basic_land_type.color subtype in
  let instant =
    I.put_in_hand
      t
      ~owner:Seat_0
      (Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ color ] "Mana probe")
  in
  let opt = I.put_in_hand t ~owner:Seat_0 (card "Opt") in
  let ev = I.evaluated_object t obj.id |> Option.value_exn in
  assert (Evaluated_characteristics.is_creature ev);
  assert (Evaluated_characteristics.has_basic_land_type ev subtype);
  [%test_eq: int option] None (cast_index (priority t Seat_0) instant);
  [%test_eq: int] 0 (I.open_mana_sources t Seat_0);
  (match until t (fun () -> Zone.equal dress.zone Graveyard) with
   | Seat_0, Priority _ -> ()
   | _ -> failwith "Expected priority after Dress Down was sacrificed");
  [%test_eq: Phase.t] End_step (I.phase t);
  let ev = I.evaluated_object t obj.id |> Option.value_exn in
  assert (Evaluated_characteristics.is_creature ev);
  (* Blood Moon replaces the original Island type. Urborg keeps it. *)
  [%test_eq: bool]
    (not (Basic_land_type.equal subtype Mountain))
    (Option.is_some (cast_index (priority t Seat_0) opt));
  cast t Seat_0 instant;
  assert payer.tapped;
  [%test_eq: Zone.t] Stack instant.zone;
  [%test_eq: Card.Color.t list] [ color ] instant.mana_spent_colors
;;

let%test_unit "CR 305.6 and 106.7: Dress Down removes printed Island mana from direct \
               and reflected payments"
  =
  List.iter [ None; Some "Fellwar Stone"; Some "Exotic Orchard" ] ~f:(fun source ->
    loss_and_restoration ~land_name:"Island" ~type_change:None ~subtype:Island ~source)
;;

let%test_unit "CR 305.7 and 613.1f: Dress Down also removes mana granted by Urborg and \
               Blood Moon"
  =
  (* An Orchard would itself gain the corresponding mana ability. *)
  List.iter [ None; Some "Fellwar Stone" ] ~f:(fun source ->
    loss_and_restoration
      ~land_name:"Island"
      ~type_change:(Some "Urborg, Tomb of Yawgmoth")
      ~subtype:Swamp
      ~source;
    loss_and_restoration
      ~land_name:"Watery Grave"
      ~type_change:(Some "Blood Moon")
      ~subtype:Mountain
      ~source)
;;

let%test_unit "An animated Swamp under Humility still enables a noncreature Tainted Isle" =
  let t = engine () in
  let swamp = I.put_on_battlefield t ~owner:Seat_0 (card "Swamp") in
  animate t swamp;
  ignore (I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Humility") : Cr_object.t);
  let isle = I.put_on_battlefield t ~owner:Seat_0 (card "Tainted Isle") in
  [%test_eq: int] 1 (I.open_mana_sources t Seat_0);
  cast t Seat_0 (I.put_in_hand t ~owner:Seat_0 (card "Opt"));
  assert (isle.tapped && not swamp.tapped)
;;

let%test_unit "CR 302.6 and 106.7: summoning sickness prevents payment but preserves \
               reflection"
  =
  let t = engine () in
  let island =
    I.put_on_battlefield t ~owner:Seat_0 ~summoning_sick:true (card "Island")
  in
  animate t island;
  let stone = I.put_on_battlefield t ~owner:Seat_1 (card "Fellwar Stone") in
  let opt = I.put_in_hand t ~owner:Seat_1 (card "Opt") in
  [%test_eq: int] 0 (I.open_mana_sources t Seat_0);
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  pass t Seat_0;
  cast t Seat_1 opt;
  assert (stone.tapped && not island.tapped)
;;

let%test_unit "CR 613.7: only a later grant of a colorless tap ability survives Dress \
               Down"
  =
  let t = engine () in
  let creature = I.put_on_battlefield t ~owner:Seat_0 (card "Soul Warden") in
  let dress = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Dress Down") in
  apply t creature ~timestamp:creature.timestamp 80003 (Grant_ability (Tap_for_mana Colorless));
  [%test_eq: int] 0 (I.open_mana_sources t Seat_0);
  apply t creature ~timestamp:(dress.timestamp + 1) 80004 (Grant_ability (Tap_for_mana Colorless));
  [%test_eq: int] 1 (I.open_mana_sources t Seat_0)
;;

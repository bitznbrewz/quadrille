open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let grasp_one t seat name =
  let held = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name) in
  let grasp = I.put_in_hand t ~owner:seat (card "Grasp of Fate") in
  I.set_phase t ~active:seat Precombat_main;
  I.add_mana t seat (Color W) 3;
  cast t seat grasp;
  let rec select () =
    match until t (fun () -> List.is_empty (I.stack_entries t)) with
    | actual, Choose_options { options; min_choices = 0; max_choices = 1; _ } ->
      [%test_eq: Seat.t] seat actual;
      let selected =
        List.filter_mapi options ~f:(fun i label ->
          Option.some_if (String.is_substring label ~substring:name) i)
      in
      act t seat (Choose_option_indices selected);
      select ()
    | _, Priority _ -> ()
    | _, prompt ->
      raise_s [%message "Unexpected Grasp choice" (prompt : Action.Prompt_kind.t)]
  in
  select ();
  assert (Zone.equal held.zone Exile && Zone.equal grasp.zone Battlefield);
  held, grasp
;;

let farewell t modes =
  I.set_phase t ~active:Seat_0 Precombat_main;
  let spell = I.put_in_hand t ~owner:Seat_0 (from_catalog "Farewell") in
  I.add_mana t Seat_0 (Color W) 6;
  cast t Seat_0 spell;
  match decision t with
  | Seat_0, Choose_options { options; min_choices = 1; max_choices = 4; _ } ->
    let select substring =
      List.find_mapi_exn options ~f:(fun i label ->
        Option.some_if (String.is_substring label ~substring) i)
    in
    act t Seat_0 (Choose_option_indices (List.map modes ~f:select))
  | _ -> failwith "Expected Farewell modes"
;;

let%test_unit "CR 610.3d and 613.7m. Simultaneously exiled Grasps return both cards \
               together"
  =
  List.iter [ false; true ] ~f:(fun third ->
    List.iter [ false; true ] ~f:(fun reverse ->
      let t = engine ~active:Seat_1 () in
      let toad, first = grasp_one t Seat_1 "Twenty-Toed Toad" in
      let folio, second = grasp_one t Seat_2 "Folio of Fancies" in
      let third_grasp =
        if third
        then (
          let spell = I.put_in_hand t ~owner:Seat_3 (card "Grasp of Fate") in
          I.set_phase t ~active:Seat_3 Precombat_main;
          I.add_mana t Seat_3 (Color W) 3;
          cast t Seat_3 spell;
          for _ = 1 to 2 do
            match until t (fun () -> false) with
            | Seat_3, Choose_options { options = [ choice ]; _ } ->
              assert (String.is_substring choice ~substring:"Grasp of Fate");
              act t Seat_3 (Choose_option_indices [ 0 ])
            | _ -> failwith "Expected one opposing Grasp"
          done;
          Some spell)
        else (
          farewell t [ "enchantments" ];
          None)
      in
      (match until t (fun () -> List.is_empty (I.stack_entries t)) with
       | Seat_0, Choose_options { header; options; min_choices = 2; max_choices = 2 } ->
         assert (String.is_substring header ~substring:"oldest first");
         assert (Zone.equal first.zone Exile && Zone.equal second.zone Exile);
         assert (Zone.equal toad.zone Exile && Zone.equal folio.zone Exile);
         [%test_eq: int] 0 (Commander_zones_test.resolved t "Farewell");
         let index (obj : Cr_object.t) =
           List.find_mapi_exn options ~f:(fun i label ->
             Option.some_if (String.is_substring label ~substring:(Cr_object.physical_name obj)) i)
         in
         let order = if reverse then [ folio; toad ] else [ toad; folio ] in
         act t Seat_0 (Choose_option_indices (List.map order ~f:index))
       | _ -> failwith "No simultaneous return decision");
      settle t;
      [%test_eq: bool] reverse (toad.timestamp > folio.timestamp);
      assert (Zone.equal toad.zone Battlefield && Zone.equal folio.zone Battlefield);
      List.iter [ first; second ] ~f:(fun grasp ->
        [%test_eq: Ids.Card_instance_id.t option]
          (Option.map third_grasp ~f:(fun o -> o.id))
          grasp.exiled_by);
      [%test_eq: int]
        (if third then 0 else 1)
        (Commander_zones_test.resolved t "Farewell")))
;;

let%test_unit "CR 608.2c. Farewell exiles artifacts before creatures regardless of \
               selection order"
  =
  List.iter [ false; true ] ~f:(fun reverse ->
    let t = engine ~active:Seat_1 () in
    let toad, grasp = grasp_one t Seat_1 "Twenty-Toed Toad" in
    I.set_phase t ~active:Seat_0 Precombat_main;
    let torque =
      I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Liquimetal Torque")
    in
    Cr_rules_test.Activation_test.activate
      t
      torque
      "Make permanent"
      ~target:(Permanent grasp.id);
    settle t;
    let modes = [ "creatures"; "artifacts" ] in
    farewell t (if reverse then List.rev modes else modes);
    settle t;
    (* Exiling the artifact Grasp releases Toad. The next instruction sees it. *)
    [%test_eq: Zone.t] Exile grasp.zone;
    [%test_eq: Zone.t] Exile toad.zone;
    assert (Option.is_none toad.exiled_by))
;;

open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let put t seat name = I.put_on_battlefield t ~owner:seat (from_catalog name)
let grave t seat name = I.put_in_graveyard t ~owner:seat (from_catalog name)
let imotekh = "Imotekh the Stormlord"

let tokens t seat =
  List.count (I.battlefield t) ~f:(fun obj ->
    obj.is_token && Seat.equal obj.controller seat)
;;

let check_pair t seat (source : Cr_object.t) =
  (match
     until t (fun () ->
       List.exists (I.stack_entries t) ~f:(fun item ->
         Ids.Card_instance_id.equal item.source_card_id source.id))
   with
   | _, Priority _ -> ()
   | _ -> failwith "Expected exactly one trigger for the entire group");
  [%test_eq: int]
    1
    (List.count (I.stack_entries t) ~f:(fun item ->
       Ids.Card_instance_id.equal item.source_card_id source.id));
  [%test_eq: int] 0 (tokens t seat);
  settle t;
  [%test_eq: int] 2 (tokens t seat)
;;

let%test_unit "CR 603.2c. Farewell exiles two artifacts together, once per graveyard" =
  let t = engine () in
  let observers =
    List.map [ Seat.Seat_0; Seat_1; Seat_2 ] ~f:(fun s -> put t s imotekh)
  in
  let cards =
    List.map
      [ Seat.Seat_0, "Sol Ring"
      ; Seat_0, "Liquimetal Torque"
      ; Seat_1, "Arcane Signet"
      ; Seat_2, "Opt"
      ]
      ~f:(fun (s, n) -> grave t s n)
  in
  Simultaneous_exile_test.farewell t [ "graveyards" ];
  let exiled () = List.for_all cards ~f:(fun o -> Zone.equal o.zone Exile) in
  (match until t exiled with
   | _, Priority _ -> ()
   | _ -> failwith "Two artifacts leaving together must give a single trigger");
  let sources = List.map (I.stack_entries t) ~f:(fun item -> item.source_card_id) in
  [%test_eq: Ids.Card_instance_id.t list]
    (List.rev_map (List.take observers 2) ~f:(fun o -> o.id))
    sources;
  settle t;
  [%test_eq: int list]
    [ 2; 2; 0 ]
    (List.map [ Seat.Seat_0; Seat_1; Seat_2 ] ~f:(tokens t))
;;

let%test_unit "CR 603.10a. Reanimation sees the prior Imotekh, never the one entering" =
  List.iter [ false; true ] ~f:(fun entering ->
    let t = engine () in
    let source = if entering then None else Some (put t Seat_0 imotekh) in
    let victim = grave t Seat_0 (if entering then imotekh else "Ornithopter") in
    let spell = I.put_in_hand t ~owner:Seat_0 (from_catalog "Reanimate") in
    I.add_mana t Seat_0 (Color B) 1;
    cast t Seat_0 spell ~target:(Permanent victim.id);
    (match source with
     | Some source -> check_pair t Seat_0 source
     | None ->
       settle t;
       [%test_eq: int] 0 (tokens t Seat_0));
    [%test_eq: Zone.t] Battlefield victim.zone)
;;

let%test_unit "CR 601.2a. An artifact cast via Emry leaves the graveyard for the stack" =
  let t = engine () in
  let source = put t Seat_0 imotekh in
  let emry = put t Seat_0 "Emry, Lurker of the Loch" in
  let ring = grave t Seat_0 "Sol Ring" in
  I.add_mana t Seat_0 Colorless 1;
  Cr_rules_test.Activation_test.activate
    t
    emry
    "Enable casting"
    ~target:(Permanent ring.id);
  settle t;
  [%test_eq: int] 0 (tokens t Seat_0);
  cast t Seat_0 ring;
  [%test_eq: Zone.t] Stack ring.zone;
  [%test_eq: int] 2 (List.length (I.stack_entries t));
  check_pair t Seat_0 source;
  [%test_eq: Zone.t] Battlefield ring.zone
;;

let%test_unit "CR 602.2. Psychic Frog exiles three artifacts together for one activation" =
  let t = engine () in
  let source = put t Seat_0 imotekh in
  let frog = put t Seat_0 "Psychic Frog" in
  let artifacts =
    List.map [ "Sol Ring"; "Arcane Signet"; "Liquimetal Torque" ] ~f:(grave t Seat_0)
  in
  Cr_rules_test.Activation_test.activate t frog "Exile 3";
  (match decision t with
   | Seat_0, Choose_options { min_choices = 3; max_choices = 3; _ } ->
     act t Seat_0 (Choose_option_indices [ 2; 0; 1 ])
   | _ -> failwith "Expected Psychic Frog's exile cost");
  List.iter artifacts ~f:(fun o -> [%test_eq: Zone.t] Exile o.zone);
  check_pair t Seat_0 source
;;

let%test_unit "CR 603.6a. Rest in Peace stacks graveyard exile independently of its \
               static ability"
  =
  List.iter [ false; true ] ~f:(fun bounce ->
    let t = engine () in
    let source = put t Seat_0 imotekh in
    let cards =
      [ grave t Seat_0 "Liquimetal Torque"
      ; grave t Seat_0 "Sol Ring"
      ; grave t Seat_1 "Opt"
      ]
    in
    let rip = I.put_in_hand t ~owner:Seat_0 (from_catalog "Rest in Peace") in
    let response =
      I.put_in_hand t ~owner:Seat_0 (from_catalog (if bounce then "Boomerang" else "Opt"))
    in
    I.add_mana t Seat_0 (Color W) 2;
    I.add_mana t Seat_0 (Color U) 2;
    cast t Seat_0 rip;
    (match until t (fun () -> Zone.equal rip.zone Battlefield) with
     | Seat_0, Priority _ -> ()
     | _ -> failwith "Expected priority over Rest in Peace's trigger");
    let trigger = List.hd_exn (I.stack_entries t) in
    [%test_eq: Ids.Card_instance_id.t] rip.id trigger.source_card_id;
    List.iter cards ~f:(fun o -> [%test_eq: Zone.t] Graveyard o.zone);
    if bounce
    then cast t Seat_0 response ~target:(Permanent rip.id)
    else cast t Seat_0 response;
    if not bounce
    then (
      match until t (fun () -> false) with
      | Seat_0, Choose_options { header; min_choices = 0; _ } ->
        assert (String.is_substring (String.lowercase header) ~substring:"scry");
        act t Seat_0 (Choose_option_indices [])
      | _ -> failwith "Expected scry");
    (match until t (fun () -> not (Zone.equal response.zone Stack)) with
     | Seat_0, Priority _ -> ()
     | _ -> failwith "Expected Rest in Peace's trigger to wait for the response");
    [%test_eq: Zone.t] (if bounce then Hand else Battlefield) rip.zone;
    [%test_eq: Zone.t] (if bounce then Graveyard else Exile) response.zone;
    List.iter cards ~f:(fun o -> [%test_eq: Zone.t] Graveyard o.zone);
    check_pair t Seat_0 source;
    List.iter (response :: cards) ~f:(fun o -> [%test_eq: Zone.t] Exile o.zone))
;;

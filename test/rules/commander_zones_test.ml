open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let cast_liesa t (liesa : Cr_object.t) =
  I.add_mana t Seat_1 (Color W) 3;
  I.add_mana t Seat_1 (Color B) 2;
  cast t Seat_1 liesa;
  settle t;
  [%test_eq: Zone.t] Battlefield liesa.zone
;;

let setup ?(stolen = false) () =
  let t = engine ~active:Seat_1 () in
  let liesa = List.hd_exn (I.command_zone t Seat_1) in
  cast_liesa t liesa;
  [%test_eq: int] 1 (I.commander_casts t Seat_1);
  if stolen then Control_elim_test.grant t liesa Seat_2;
  I.set_phase t ~active:Seat_0 Precombat_main;
  t, liesa
;;

let remove t (liesa : Cr_object.t) name color mana =
  let removal = I.put_in_hand t ~owner:Seat_0 (from_catalog name) in
  I.add_mana t Seat_0 (Color color) mana;
  cast t Seat_0 removal ~target:(Permanent liesa.id);
  removal
;;

let owner_choice t (obj : Cr_object.t) ~before ~alternative =
  let seat, prompt = until t (fun () -> List.is_empty (I.stack_entries t)) in
  [%test_eq: Seat.t] obj.owner seat;
  (match prompt with
   | Choose_options { header; min_choices = 1; max_choices = 1; options } ->
     assert (String.is_substring header ~substring:obj.oracle.name);
     [%test_eq: string list] [ "Command zone"; alternative ] options
   | _ -> raise_s [%message "Missing commander choice" (prompt : Action.Prompt_kind.t)]);
  [%test_eq: Zone.t] before obj.zone;
  let stamp = obj.timestamp in
  let stack = I.stack_labels t in
  List.iter
    [ Seat.Seat_2, [ 0 ]; seat, []; seat, [ 2 ]; seat, [ 0; 1 ] ]
    ~f:(fun (s, indices) ->
      assert (Result.is_error (Cr_engine.apply_action t s (Choose_option_indices indices)));
      [%test_eq: Zone.t] before obj.zone;
      assert (Timestamp.equal stamp obj.timestamp);
      [%test_eq: string list] stack (I.stack_labels t);
      [%test_eq: Seat.t * Action.Prompt_kind.t] (seat, prompt) (decision t))
;;

let answer t ~return = act t Seat_1 (Choose_option_indices [ (if return then 0 else 1) ])

let resolved t name =
  List.count (Cr_engine.events t) ~f:(fun event ->
    match event.payload with
    | Stack_resolved { card_name; _ } -> String.equal card_name name
    | _ -> false)
;;

let%test_unit "CR 903.9a: Liesa dies before the owner chooses, then death triggers stack \
               exactly once"
  =
  List.iter [ false; true ] ~f:(fun return ->
    let t, liesa = setup ~stolen:true () in
    let shooter =
      I.put_on_battlefield t ~owner:Seat_2 ~tapped:true (card "Goblin Sharpshooter")
    in
    let grasp = remove t liesa "Infernal Grasp" B 2 in
    owner_choice t liesa ~before:Graveyard ~alternative:"Leave in graveyard";
    [%test_eq: Zone.t] Graveyard grasp.zone;
    [%test_eq: int] 1 (resolved t "Infernal Grasp");
    [%test_eq: int] 36 (I.life t Seat_0);
    assert (shooter.tapped && List.is_empty (I.stack_entries t));
    answer t ~return;
    [%test_eq: int] 1 (List.length (I.stack_entries t));
    let trigger = List.hd_exn (I.stack_entries t) in
    [%test_eq: Ids.Card_instance_id.t] shooter.id trigger.source_card_id;
    settle t;
    assert (not shooter.tapped);
    [%test_eq: Zone.t] (if return then Command else Graveyard) liesa.zone;
    [%test_eq: int] 1 (resolved t "Infernal Grasp");
    [%test_eq: int] 1 (I.commander_casts t Seat_1);
    I.run_sbas_and_flush_triggers t;
    ignore (priority t Seat_0 : Action.Legal_choice.t list))
;;

let%test_unit "CR 903.9a: Swords gives the controller life before the owner can choose \
               command"
  =
  List.iter [ false; true ] ~f:(fun return ->
    let t, liesa = setup ~stolen:true () in
    let swords = remove t liesa "Swords to Plowshares" W 1 in
    owner_choice t liesa ~before:Exile ~alternative:"Leave in exile";
    [%test_eq: Zone.t] Graveyard swords.zone;
    [%test_eq: int] 1 (resolved t "Swords to Plowshares");
    [%test_eq: int] 45 (I.life t Seat_2);
    [%test_eq: int] 40 (I.life t Seat_1);
    answer t ~return;
    settle t;
    [%test_eq: Zone.t] (if return then Command else Exile) liesa.zone;
    [%test_eq: int] 45 (I.life t Seat_2))
;;

let%test_unit "Rest in Peace prevents death but still permits a single commander choice \
               in exile"
  =
  let t, liesa = setup () in
  let shooter =
    I.put_on_battlefield t ~owner:Seat_2 ~tapped:true (card "Goblin Sharpshooter")
  in
  ignore
    (I.put_on_battlefield t ~owner:Seat_2 (from_catalog "Rest in Peace") : Cr_object.t);
  ignore (remove t liesa "Infernal Grasp" B 2 : Cr_object.t);
  owner_choice t liesa ~before:Exile ~alternative:"Leave in exile";
  answer t ~return:false;
  settle t;
  [%test_eq: Zone.t] Exile liesa.zone;
  assert shooter.tapped
;;

let add_zedruu t =
  let zedruu = List.hd_exn (I.command_zone t Seat_0) in
  List.iter [ Card.Color.U; R; W; W ] ~f:(fun c -> I.add_mana t Seat_0 (Color c) 1);
  cast t Seat_0 zedruu;
  settle t;
  zedruu
;;

let%test_unit "CR 101.4, 704.3: Fumigate finishes before both owners decide in APNAP \
               order"
  =
  let t, liesa = setup () in
  let zedruu = add_zedruu t in
  I.set_phase t ~active:Seat_1 Precombat_main;
  let wipe = I.put_in_hand t ~owner:Seat_1 (from_catalog "Fumigate") in
  I.add_mana t Seat_1 (Color W) 5;
  cast t Seat_1 wipe;
  owner_choice t liesa ~before:Graveyard ~alternative:"Leave in graveyard";
  [%test_eq: int] 40 (I.life t Seat_1);
  [%test_eq: Zone.t] Graveyard zedruu.zone;
  answer t ~return:true;
  owner_choice t zedruu ~before:Graveyard ~alternative:"Leave in graveyard";
  [%test_eq: Zone.t] Graveyard liesa.zone;
  act t Seat_0 (Choose_option_indices [ 1 ]);
  settle t;
  [%test_eq: Zone.t] Command liesa.zone;
  [%test_eq: Zone.t] Graveyard zedruu.zone;
  [%test_eq: int] 1 (resolved t "Fumigate");
  [%test_eq: int]
    2
    (List.count (Cr_engine.events t) ~f:(fun e ->
       match e.payload with
       | Permanent_destroyed { returned_to_command_zone; _ } ->
         assert (not returned_to_command_zone);
         true
       | _ -> false))
;;

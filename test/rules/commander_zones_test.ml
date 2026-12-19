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

let owner_choice ?prior t (obj : Cr_object.t) ~before ~alternative =
  let seat, prompt = until t (fun () -> List.is_empty (I.stack_entries t)) in
  [%test_eq: Seat.t] obj.owner seat;
  (match prompt with
   | Choose_options { header; min_choices = 1; max_choices = 1; options } ->
     assert (String.is_substring header ~substring:(Cr_object.physical_name obj));
     Option.iter prior ~f:(fun substring ->
       assert (String.is_substring header ~substring));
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
  owner_choice
    ~prior:"Seat_1 chose command zone for Liesa"
    t
    zedruu
    ~before:Graveyard
    ~alternative:"Leave in graveyard";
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

let%test_unit "CR 903.9b: Rift suspends before the move and only a command-zone recast \
               pays Liesa's life tax"
  =
  List.iter [ false; true ] ~f:(fun return ->
    let t, liesa = setup ~stolen:true () in
    let rift = remove t liesa "Cyclonic Rift" U 2 in
    owner_choice t liesa ~before:Battlefield ~alternative:"Put into hand";
    [%test_eq: Zone.t] Stack rift.zone;
    [%test_eq: string list] [ "Cyclonic Rift" ] (I.stack_labels t);
    [%test_eq: Seat.t] Seat_2 liesa.controller;
    [%test_eq: int] 0 (resolved t "Cyclonic Rift");
    answer t ~return;
    settle t;
    [%test_eq: Zone.t] Graveyard rift.zone;
    [%test_eq: Zone.t] (if return then Command else Hand) liesa.zone;
    [%test_eq: int] 1 (resolved t "Cyclonic Rift");
    I.set_phase t ~active:Seat_1 Precombat_main;
    cast_liesa t liesa;
    [%test_eq: int] (if return then 38 else 40) (I.life t Seat_1);
    [%test_eq: int] (if return then 2 else 1) (I.commander_casts t Seat_1))
;;

let tuck t (liesa : Cr_object.t) ~top ~return =
  let channel = I.put_in_hand t ~owner:Seat_0 (from_catalog "Moonsnare Prototype") in
  I.add_mana t Seat_0 (Color U) 5;
  Cr_rules_test.Activation_test.activate
    t
    ~target:(Permanent liesa.id)
    channel
    "[Channel]";
  (match until t (fun () -> List.is_empty (I.stack_entries t)) with
   | Seat_1, Choose_options { options = [ "Top"; "Bottom" ]; _ } ->
     act t Seat_1 (Choose_option_indices [ (if top then 0 else 1) ])
   | _, prompt ->
     raise_s [%message "Missing library choice" (prompt : Action.Prompt_kind.t)]);
  owner_choice t liesa ~before:Battlefield ~alternative:"Put into library";
  let item = List.hd_exn (I.stack_entries t) in
  [%test_eq: Ids.Card_instance_id.t] channel.id item.source_card_id;
  answer t ~return;
  settle t;
  [%test_eq: Zone.t] Graveyard channel.zone
;;

let%test_unit "CR 903.9b: the owner may replace a library move independently of top or \
               bottom"
  =
  List.iter [ false; true ] ~f:(fun top ->
    List.iter [ false; true ] ~f:(fun return ->
      let t, liesa = setup ~stolen:true () in
      let ids () = List.map (I.library t Seat_1) ~f:(fun obj -> obj.id) in
      let before = ids () in
      tuck t liesa ~top ~return;
      [%test_eq: Zone.t] (if return then Command else Library) liesa.zone;
      [%test_eq: Ids.Card_instance_id.t list]
        (if return
         then before
         else if top
         then liesa.id :: before
         else before @ [ liesa.id ])
        (ids ())))
;;

let%test_unit "CR 101.4: overloaded Rift waits for both owners before moving anything" =
  let t, liesa = setup () in
  let zedruu = add_zedruu t in
  I.set_phase t ~active:Seat_3 Precombat_main;
  let rock = I.put_on_battlefield t ~owner:Seat_2 (card "Sol Ring") in
  let rift = I.put_in_hand t ~owner:Seat_3 (card "Cyclonic Rift") in
  I.add_mana t Seat_3 (Color U) 7;
  cast t Seat_3 rift;
  owner_choice t zedruu ~before:Battlefield ~alternative:"Put into hand";
  act t Seat_0 (Choose_option_indices [ 0 ]);
  owner_choice
    ~prior:"Seat_0 chose command zone for Zedruu"
    t
    liesa
    ~before:Battlefield
    ~alternative:"Put into hand";
  [%test_eq: Zone.t] Battlefield zedruu.zone;
  [%test_eq: Zone.t] Battlefield rock.zone;
  answer t ~return:false;
  settle t;
  [%test_eq: Zone.t] Hand rock.zone;
  [%test_eq: Zone.t] Hand liesa.zone;
  [%test_eq: Zone.t] Command zedruu.zone;
  [%test_eq: int] 1 (resolved t "Cyclonic Rift");
  I.set_phase t ~active:Seat_0 Precombat_main;
  List.iter [ Card.Color.U; R; W; W ] ~f:(fun c -> I.add_mana t Seat_0 (Color c) 1);
  assert (Option.is_none (cast_index (priority t Seat_0) zedruu));
  I.set_phase t ~active:Seat_0 Precombat_main;
  I.add_mana t Seat_0 Colorless 2;
  cast t Seat_0 zedruu;
  settle t;
  [%test_eq: int] 2 (I.commander_casts t Seat_0)
;;

let%test_unit "Path to Exile lets the stolen commander's controller search before its \
               owner decides"
  =
  let t, liesa = setup ~stolen:true () in
  ignore (remove t liesa "Path to Exile" W 1 : Cr_object.t);
  (match until t (Fn.const false) with
   | Seat_2, Choose_options { options = [ "Search"; "Decline" ]; _ } ->
     act t Seat_2 (Choose_option_indices [ 0 ])
   | _ -> failwith "Expected the controller's search decision");
  (match until t (fun () -> false) with
   | Seat_2, Choose_options { header = "Search for a land"; _ } -> ()
   | _, prompt ->
     raise_s [%message "Expected the search first" (prompt : Action.Prompt_kind.t)]);
  [%test_eq: Zone.t] Exile liesa.zone;
  [%test_eq: int] 0 (resolved t "Path to Exile");
  act t Seat_2 (Choose_option_indices [ 0 ]);
  owner_choice t liesa ~before:Exile ~alternative:"Leave in exile";
  [%test_eq: int] 1 (resolved t "Path to Exile");
  answer t ~return:false;
  settle t;
  [%test_eq: Zone.t] Exile liesa.zone
;;

let%test_unit "Countering a commander spell leaves a graveyard choice and counts as a \
               cast"
  =
  let t = engine ~active:Seat_1 () in
  let liesa = List.hd_exn (I.command_zone t Seat_1) in
  I.add_mana t Seat_1 (Color W) 3;
  I.add_mana t Seat_1 (Color B) 2;
  cast t Seat_1 liesa;
  let sid = (List.hd_exn (I.stack_entries t)).stack_id in
  let counter = I.put_in_hand t ~owner:Seat_2 (from_catalog "Counterspell") in
  I.add_mana t Seat_2 (Color U) 2;
  ignore (priority t Seat_1 : Action.Legal_choice.t list);
  pass t Seat_1;
  cast t Seat_2 counter ~target:(Stack_item sid);
  owner_choice t liesa ~before:Graveyard ~alternative:"Leave in graveyard";
  answer t ~return:true;
  settle t;
  [%test_eq: Zone.t] Command liesa.zone;
  [%test_eq: int] 1 (I.commander_casts t Seat_1)
;;

let grasp_aura t ~owner =
  let victim = I.put_on_battlefield t ~owner (card "Goblin Sharpshooter") in
  let aura = I.put_on_battlefield t ~owner:Seat_2 (from_catalog "Darksteel Mutation") in
  I.attach_to t ~attachment_id:aura.id ~target_id:victim.id;
  let grasp = I.put_in_hand t ~owner:Seat_0 (card "Grasp of Fate") in
  I.add_mana t Seat_0 (Color W) 3;
  cast t Seat_0 grasp;
  let rec choose_targets () =
    match until t (fun () -> List.is_empty (I.stack_entries t)) with
    | Seat_0, Choose_options { options; _ } ->
      let indices =
        List.filter_mapi options ~f:(fun i option ->
          Option.some_if (String.is_prefix option ~prefix:"Darksteel Mutation") i)
      in
      act t Seat_0 (Choose_option_indices indices);
      choose_targets ()
    | _, Priority _ -> ()
    | _, prompt -> raise_s [%message "Unexpected choice" (prompt : Action.Prompt_kind.t)]
  in
  choose_targets ();
  [%test_eq: Zone.t] Exile aura.zone;
  victim, aura, grasp
;;

let%test_unit "An Aura returning on player elimination and the dead commander's choice \
               both finish"
  =
  let t, liesa = setup () in
  let victim, aura, _ = grasp_aura t ~owner:Seat_3 in
  I.set_life t Seat_0 4;
  I.set_phase t ~active:Seat_0 Precombat_main;
  ignore (remove t liesa "Infernal Grasp" B 2 : Cr_object.t);
  (* CR 704.3. The return to command and loss are simultaneous. The Aura can only return
     as a consequence of the player leaving. *)
  owner_choice t liesa ~before:Graveyard ~alternative:"Leave in graveyard";
  answer t ~return:true;
  (match decision t with
   | Seat_2, Choose_options { header; _ } ->
     assert (String.is_substring header ~substring:"enchants")
   | _, prompt ->
     raise_s [%message "Missing Aura attachment" (prompt : Action.Prompt_kind.t)]);
  assert (not (I.is_alive t Seat_0));
  act t Seat_2 (Choose_option_indices [ 0 ]);
  settle t;
  [%test_eq: Zone.t] Command liesa.zone;
  [%test_eq: Zone.t] Battlefield aura.zone;
  [%test_eq: Ids.Card_instance_id.t option] (Some victim.id) aura.attached_to
;;

let%test_unit "CR 610.3 and 303.4f–g. A returning Aura can enchant only creatures that \
               survive overloaded Rift"
  =
  List.iter [ true; false ] ~f:(fun survives ->
    let t, liesa = setup () in
    let owner = if survives then Seat.Seat_3 else Seat_2 in
    (* Grasp enters last, so visiting the battlefield one object at a time would let the
       returning Aura try to enchant a departing creature. *)
    let victim, aura, grasp = grasp_aura t ~owner in
    I.set_phase t ~active:Seat_3 Precombat_main;
    let rift = I.put_in_hand t ~owner:Seat_3 (card "Cyclonic Rift") in
    I.add_mana t Seat_3 (Color U) 7;
    cast t Seat_3 rift;
    owner_choice t liesa ~before:Battlefield ~alternative:"Put into hand";
    [%test_eq: Zone.t] Battlefield grasp.zone;
    [%test_eq: Zone.t] Exile aura.zone;
    answer t ~return:false;
    [%test_eq: Zone.t] Hand liesa.zone;
    [%test_eq: Zone.t] Hand grasp.zone;
    if survives
    then (
      (match decision t with
       | Seat_2, Choose_options { header; options; _ } ->
         assert (String.is_substring header ~substring:"enchants");
         [%test_eq: string list]
           [ sprintf "%s (#%d)" (Cr_object.physical_name victim) (Ids.Card_instance_id.to_int victim.id)
           ]
           options
       | _, prompt ->
         raise_s [%message "Expected Aura attachment" (prompt : Action.Prompt_kind.t)]);
      [%test_eq: Zone.t] Stack rift.zone;
      [%test_eq: int] 0 (resolved t "Cyclonic Rift");
      act t Seat_2 (Choose_option_indices [ 0 ]));
    settle t;
    [%test_eq: Zone.t] Graveyard rift.zone;
    [%test_eq: int] 1 (resolved t "Cyclonic Rift");
    [%test_eq: Zone.t] (if survives then Battlefield else Hand) victim.zone;
    [%test_eq: Zone.t] (if survives then Battlefield else Exile) aura.zone;
    [%test_eq: Ids.Card_instance_id.t option]
      (Option.some_if survives victim.id)
      aura.attached_to)
;;

let%test_unit "Chaos Warp shuffles and reports the reveal even if the commander avoids \
               the library"
  =
  List.iter [ true; false ] ~f:(fun return ->
    let t, liesa = setup () in
    let library () = List.map (I.library t Seat_1) ~f:(fun obj -> obj.id) in
    let before = library () in
    let warp = remove t liesa "Chaos Warp" R 3 in
    owner_choice t liesa ~before:Battlefield ~alternative:"Put into library";
    [%test_eq: Ids.Card_instance_id.t list] before (library ());
    [%test_eq: Zone.t] Stack warp.zone;
    answer t ~return;
    let reports =
      List.filter_map (Cr_engine.events t) ~f:(fun evt ->
        match evt.payload with
        | Stack_resolved { card_name = "Chaos Warp"; effect_summary; _ } ->
          Some effect_summary
        | _ -> None)
    in
    [%test_eq: int] 1 (List.length reports);
    assert (String.is_prefix (List.hd_exn reports) ~prefix:"Chaos Warped Liesa");
    assert (not (List.equal Ids.Card_instance_id.equal before (library ())));
    [%test_eq: bool] return (Zone.equal liesa.zone Command);
    [%test_eq: Zone.t] Graveyard warp.zone)
;;

let%test_unit "CR 104.2a: no commander decision survives the last opponent's elimination" =
  let t, liesa = setup () in
  I.set_life t Seat_2 0;
  I.set_life t Seat_3 0;
  I.set_life t Seat_0 4;
  ignore (remove t liesa "Infernal Grasp" B 2 : Cr_object.t);
  let rec finish () =
    match Cr_engine.advance t with
    | Finished (Winner Seat_1) -> ()
    | Needs_decision { seat; prompt = Priority _; _ } ->
      pass t seat;
      finish ()
    | result ->
      raise_s
        [%message
          "Expected the last opponent to lose" (result : Engine_intf.Step_result.t)]
  in
  finish ();
  [%test_eq: (Seat.t * Action.Prompt_kind.t) option] None (I.pending_prompt t);
  let count = List.length (Cr_engine.events t) in
  assert (Result.is_error (Cr_engine.apply_action t Seat_1 (Choose_option_indices [ 0 ])));
  [%test_eq: int] count (List.length (Cr_engine.events t));
  [%test_eq: Zone.t] Graveyard liesa.zone
;;

open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let put t name = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name)

let pay t ?(generic = 0) colored =
  let spell = Cr_rules_test.mk_card ~types:[ Instant ] ~generic ~colored "Payment" in
  cast t Seat_0 (I.put_in_hand t ~owner:Seat_0 spell)
;;

let changes t =
  Cr_engine.events t
  |> List.filter_map ~f:(fun (event : Event.t) ->
    match event.payload with
    | Life_changed
        { seat = Seat_0
        ; old_life
        ; new_life
        ; cause = Noncombat_damage { source_name; _ }
        ; _
        } -> Some (source_name, old_life - new_life)
    | Life_changed { seat = Seat_0; old_life; new_life; cause = Life_payment; _ } ->
      Some ("Paid", old_life - new_life)
    | _ -> None)
  |> List.sort ~compare:[%compare: string * int]
;;

let%test_unit "CR 120.7, 605.3b. Each land or Talisman is the source of its own damage" =
  let cases : (string * Card.Color.t) list =
    [ "Adarkar Wastes", W
    ; "Battlefield Forge", W
    ; "Caves of Koilos", B
    ; "Karplusan Forest", G
    ; "Llanowar Wastes", G
    ; "Shivan Reef", R
    ; "Underground River", B
    ; "Talisman of Conviction", W
    ; "Talisman of Creativity", R
    ; "Talisman of Dominance", B
    ; "Talisman of Hierarchy", W
    ; "Talisman of Progress", U
    ]
  in
  List.iter cases ~f:(fun (name, c) ->
    let t = engine () in
    let ghyrson = put t "Ghyrson Starn, Kelermorph" in
    let other, color =
      if String.equal name "Adarkar Wastes"
      then "Underground River", Card.Color.B
      else "Adarkar Wastes", W
    in
    let a = put t name in
    let b = put t other in
    pay t [ c; color ];
    assert (a.tapped && b.tapped);
    [%test_eq: int] 38 (I.life t Seat_0);
    [%test_eq: (string * int) list]
      (List.sort [ name, 1; other, 1 ] ~compare:[%compare: string * int])
      (changes t);
    Cr_rules_test.order_triggers t Seat_0 2;
    [%test_eq: int]
      2
      (List.count (I.stack_entries t) ~f:(fun i ->
         Ids.Card_instance_id.equal i.source_card_id ghyrson.id));
    settle t;
    [%test_eq: int] 34 (I.life t Seat_0))
;;

let%test_unit "Ancient Tomb deals two at once and a colorless Talisman activation deals \
               none"
  =
  List.iter [ false; true ] ~f:(fun colored ->
    let t = engine () in
    List.iter
      [ "Ghyrson Starn, Kelermorph"; "Ancient Tomb"; "Talisman of Progress" ]
      ~f:(fun name -> ignore (put t name : Cr_object.t));
    pay t ~generic:(if colored then 2 else 3) (if colored then [ W ] else []);
    [%test_eq: (string * int) list]
      ([ "Ancient Tomb", 2 ] @ if colored then [ "Talisman of Progress", 1 ] else [])
      (changes t);
    [%test_eq: int] (if colored then 2 else 1) (List.length (I.stack_entries t));
    settle t;
    [%test_eq: int] (if colored then 35 else 38) (I.life t Seat_0))
;;

let%test_unit "CR 119.4. Each one-life activation separately triggers Font of Agonies" =
  let cases : (string * Card.Color.t) list =
    [ "Fiery Islet", U
    ; "Silent Clearing", B
    ; "Nurturing Peatland", G
    ; "Sunbaked Canyon", R
    ; "Spire of Industry", W
    ]
  in
  List.iter cases ~f:(fun (name, c) ->
    let t = engine () in
    let font = put t "Font of Agonies" in
    ignore (put t "Darksteel Relic" : Cr_object.t);
    let a = put t name in
    let other, color =
      if String.equal name "Fiery Islet"
      then "Silent Clearing", Card.Color.B
      else "Fiery Islet", U
    in
    let b = put t other in
    pay t [ c; color ];
    assert (a.tapped && b.tapped);
    [%test_eq: (string * int) list] [ "Paid", 1; "Paid", 1 ] (changes t);
    Cr_rules_test.order_triggers t Seat_0 2;
    settle t;
    [%test_eq: int] 2 (Cr_object.counter_count font Blood);
    [%test_eq: int] 38 (I.life t Seat_0))
;;

let%test_unit "K'rrik pays for the black symbol independently of a Horizon land \
               activation"
  =
  let t = engine () in
  let font = put t "Font of Agonies" in
  let islet = put t "Fiery Islet" in
  ignore (put t "K'rrik, Son of Yawgmoth" : Cr_object.t);
  pay t [ B; U ];
  assert islet.tapped;
  [%test_eq: (string * int) list] [ "Paid", 1; "Paid", 2 ] (changes t);
  Cr_rules_test.order_triggers t Seat_0 3;
  settle t;
  [%test_eq: int] 3 (Cr_object.counter_count font Blood);
  [%test_eq: int] 37 (I.life t Seat_0)
;;

let check_cast t seat (spell : Cr_object.t) (source : Cr_object.t) life =
  I.set_life t seat life;
  let offered = Option.is_some (cast_index (priority t seat) spell) in
  [%test_eq: bool] (life >= 3) offered;
  if offered
  then (
    cast t seat spell;
    [%test_eq: int] (life - 3) (I.life t seat);
    [%test_eq: bool] (life > 3) (I.is_alive t seat))
  else (
    assert (not source.tapped);
    [%test_eq: int] life (I.life t seat);
    assert (List.is_empty (I.stack_entries t)))
;;

let%test_unit "CR 119.4, 601.2g-h. K'rrik pays after Adarkar Wastes deals damage" =
  List.iter [ 1; 2; 3; 4 ] ~f:(fun life ->
    let t = engine () in
    ignore (put t "K'rrik, Son of Yawgmoth" : Cr_object.t);
    let source = put t "Adarkar Wastes" in
    let spell = I.put_in_hand t ~owner:Seat_0 (card "Baleful Strix") in
    check_cast t Seat_0 spell source life)
;;

let%test_unit "Liesa's tax must still be payable after Caves of Koilos" =
  let module C = Commander_zones_test in
  List.iter [ 1; 2; 3; 4 ] ~f:(fun life ->
    let t, liesa = C.setup () in
    I.set_phase t ~active:Seat_0 Precombat_main;
    ignore (C.remove t liesa "Cyclonic Rift" U 2 : Cr_object.t);
    C.owner_choice t liesa ~before:Battlefield ~alternative:"Put into hand";
    C.answer t ~return:true;
    settle t;
    I.set_phase t ~active:Seat_1 Precombat_main;
    I.add_mana t Seat_1 Colorless 2;
    I.add_mana t Seat_1 (Color W) 2;
    let caves = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Caves of Koilos") in
    check_cast t Seat_1 liesa caves life)
;;

let%test_unit "Mana activations can pay the last life before taking lethal damage" =
  List.iter [ false; true ] ~f:(fun reverse ->
    let t = engine () in
    let lands = [ "Silent Clearing"; "Adarkar Wastes" ] in
    List.iter
      (if reverse then List.rev lands else lands)
      ~f:(fun name -> ignore (put t name : Cr_object.t));
    let spell = I.put_in_hand t ~owner:Seat_0 (card "Baleful Strix") in
    I.set_life t Seat_0 1;
    cast t Seat_0 spell;
    assert (not (I.is_alive t Seat_0));
    let payments =
      Cr_engine.events t
      |> List.filter_map ~f:(fun (e : Event.t) ->
        match e.payload with
        | Life_changed { seat = Seat_0; old_life; new_life; cause = Life_payment; _ } ->
          Some (old_life, new_life)
        | _ -> None)
    in
    [%test_eq: (int * int) list] [ 1, 0 ] payments;
    [%test_eq: int] (-1) (I.life t Seat_0))
;;

let grant_lifelink t (source : Cr_object.t) =
  I.add_continuous_effect
    t
    { id = 225
    ; source_id = None
    ; source_controller = Seat_0
    ; timestamp = 225
    ; duration = Until_end_of_turn
    ; filter = Specific source.id
    ; modification = Add_keyword Lifelink
    ; from_static_ability = false
    }
;;

let%test_unit "Greed can pay two after mana damage only with enough life or lifelink" =
  let module A = Cr_rules_test.Activation_test in
  List.iter
    [ 2, false, false; 2, true, true; 3, false, true ]
    ~f:(fun (life, lifelink, legal) ->
      let t = engine () in
      let greed = put t "Greed" in
      let source = put t "Caves of Koilos" in
      if lifelink then grant_lifelink t source;
      I.set_life t Seat_0 life;
      [%test_eq: bool] legal (Option.is_some (A.find t greed "Pay B"));
      if legal
      then (
        A.activate t greed "Pay B";
        [%test_eq: int] 0 (I.life t Seat_0);
        assert (not (I.is_alive t Seat_0))))
;;

let%test_unit "A player at two can use a Treasure to activate Greed instead of paying \
               for pain mana"
  =
  let t = engine () in
  let greed = put t "Greed" in
  let source = put t "Caves of Koilos" in
  let vault = put t "Treasure Vault" in
  I.add_mana t Seat_0 Colorless 2;
  Cr_rules_test.Activation_test.activate t vault "Treasure";
  Cr_rules_test.Activation_test.choose t [ "X = 1" ];
  settle t;
  I.set_life t Seat_0 2;
  I.set_phase t ~active:Seat_0 Precombat_main;
  Cr_rules_test.Activation_test.activate t greed "Pay B";
  [%test_eq: int] 0 (I.life t Seat_0);
  assert (not source.tapped)
;;

let%test_unit "Ancient Tomb can fund generic mana after Silent Clearing spends the last \
               life"
  =
  List.iter [ 1; 4 ] ~f:(fun life ->
    let t = engine () in
    let tomb = put t "Ancient Tomb" in
    let lands =
      List.map [ "Silent Clearing"; "Sunbaked Canyon"; "Nurturing Peatland" ] ~f:(put t)
    in
    I.set_life t Seat_0 life;
    pay t ~generic:2 [ B ];
    if life = 1
    then (
      [%test_eq: (string * int) list] [ "Ancient Tomb", 2; "Paid", 1 ] (changes t);
      [%test_eq: int] (-2) (I.life t Seat_0);
      assert (not (I.is_alive t Seat_0));
      List.iter (tomb :: lands) ~f:(fun o -> [%test_eq: Zone.t] Outside_game o.zone))
    else (
      [%test_eq: int] 1 (I.life t Seat_0);
      assert (I.is_alive t Seat_0);
      let tapped = List.count lands ~f:(fun o -> o.tapped) in
      [%test_eq: int] 3 (tapped + if tomb.tapped then 2 else 0)))
;;

let%test_unit "A two-mana activation costs the same life even when only one mana is spent"
  =
  let module M = Cr_mana in
  let tomb =
    M.Mana_source.colorless_source
      (Ids.Card_instance_id.of_int 1)
      ~name:"Ancient Tomb"
      ~amount:2
      ~self_damage:2
      ()
  in
  let horizon =
    { M.Mana_source.source_id = Ids.Card_instance_id.of_int 2
    ; name = "Silent Clearing"
    ; modes =
        [ Produce_choice
            { options = [ Color B; Color W ]
            ; amount = 1
            ; life_cost = 1
            ; self_damage = 0
            ; sacrifice_self = false
            ; tap_self = true
            }
        ]
    }
  in
  let treasure = M.Mana_source.treasure_source (Ids.Card_instance_id.of_int 3) in
  let solve generic =
    M.solve_payment
      ~pool:(Mana_pool.empty ())
      ~sources:[ tomb; horizon; treasure ]
      ~life_available:3
      ~life_due:1
      ~cost:(Cr_mana_cost.make ~generic [ B ])
      ()
  in
  let plan = Option.value_exn (solve 2) in
  [%test_eq: int * int] (0, 2) (plan.life_paid, plan.self_damage_taken);
  assert (Option.is_none (solve 3));
  let low =
    M.solve_payment
      ~pool:(Mana_pool.empty ())
      ~sources:[ tomb; horizon; treasure ]
      ~life_available:2
      ~life_due:1
      ~cost:(Cr_mana_cost.make ~generic:1 [ B ])
      ()
    |> Option.value_exn
  in
  [%test_eq: int * int] (1, 0) (low.life_paid, low.self_damage_taken)
;;

let forbid_life_gain t =
  let vortex = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Roiling Vortex") in
  I.add_mana t Seat_1 (Color R) 1;
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  pass t Seat_0;
  let choices = priority t Seat_1 in
  let index =
    List.find_mapi_exn choices ~f:(fun index -> function
      | Action.Legal_choice.Cast_spell { card_id; card_name; _ }
        when Ids.Card_instance_id.equal card_id vortex.id
             && String.is_substring card_name ~substring:"can't gain" -> Some index
      | _ -> None)
  in
  act t Seat_1 (Choose_legal_index { index; mana_constraint = None });
  settle t
;;

let%test_unit "CR 119.4 and 614. Greed cannot count life gain stopped by Roiling Vortex" =
  List.iter [ 2; 3 ] ~f:(fun life ->
    let t = engine () in
    forbid_life_gain t;
    let greed = put t "Greed" in
    let source = put t "Caves of Koilos" in
    grant_lifelink t source;
    I.set_life t Seat_0 life;
    I.set_phase t ~active:Seat_0 Precombat_main;
    let module A = Cr_rules_test.Activation_test in
    [%test_eq: bool] (life = 3) (Option.is_some (A.find t greed "Pay B"));
    if life = 3
    then (
      A.activate t greed "Pay B";
      [%test_eq: int] 0 (I.life t Seat_0))
    else assert (not source.tapped))
;;

let%test_unit "The Wind Crystal can fund a payment with doubled mana-source lifelink" =
  let module A = Cr_rules_test.Activation_test in
  List.iter [ false; true ] ~f:(fun floating ->
    let t = engine () in
    if floating then I.add_mana t Seat_0 (Color B) 1;
    ignore (put t "The Wind Crystal" : Cr_object.t);
    let greed = put t "Greed" in
    let source = put t "Caves of Koilos" in
    grant_lifelink t source;
    I.set_life t Seat_0 1;
    A.activate t greed "Pay B";
    let transitions =
      Cr_engine.events t
      |> List.filter_map ~f:(fun (e : Event.t) ->
        match e.payload with
        | Life_changed { seat = Seat_0; old_life; new_life; _ } ->
          Some (old_life, new_life)
        | _ -> None)
    in
    [%test_eq: (int * int) list] [ 1, 0; 0, 2; 2, 0 ] transitions)
;;

let%test_unit "CR 601.2b-h. Extra life options consider a Treasure instead of a painful \
               source"
  =
  List.iter [ false; true ] ~f:(fun deluge ->
    List.iter [ false; true ] ~f:(fun tomb ->
      List.iter [ false; true ] ~f:(fun pay_life ->
        let t = engine () in
        let vault = put t "Treasure Vault" in
        I.add_mana t Seat_0 Colorless 2;
        Cr_rules_test.Activation_test.activate t vault "Treasure";
        Cr_rules_test.Activation_test.choose t [ "X = 1" ];
        settle t;
        let coin = List.find_exn (I.battlefield t) ~f:(fun o -> o.is_token) in
        let pain = put t (if tomb then "Ancient Tomb" else "Caves of Koilos") in
        let spell =
          I.put_in_hand
            t
            ~owner:Seat_0
            (from_catalog (if deluge then "Toxic Deluge" else "Bitter Triumph"))
        in
        let spare = I.put_in_hand t ~owner:Seat_0 (card "Opt") in
        let victim = I.put_on_battlefield t ~owner:Seat_1 (card "Baleful Strix") in
        let life = if tomb then 4 else 3 in
        I.add_mana t Seat_0 (if tomb then Color B else Colorless) 1;
        if deluge then I.add_mana t Seat_0 Colorless 1;
        I.set_life t Seat_0 life;
        I.set_phase t ~active:Seat_0 Precombat_main;
        cast t Seat_0 spell ?target:(if deluge then None else Some (Permanent victim.id));
        (match decision t with
         | ( Seat_0
           , (Choose_options { options; min_choices = 1; max_choices = 1; _ } as prompt) )
           ->
           let index s =
             List.find_mapi_exn options ~f:(fun i label ->
               Option.some_if (String.is_prefix label ~prefix:s) i)
           in
           let three = index "Pay 3 life" in
           if deluge then [%test_eq: int] (life + 1) (List.length options);
           List.iter
             [ Seat.Seat_1, [ three ]; Seat_0, [ List.length options ] ]
             ~f:(fun (seat, ids) ->
               assert (
                 Result.is_error
                   (Cr_engine.apply_action t seat (Choose_option_indices ids)));
               [%test_eq: Seat.t * Action.Prompt_kind.t] (Seat_0, prompt) (decision t);
               assert (Zone.equal coin.zone Battlefield && not pain.tapped);
               [%test_eq: int] life (I.life t Seat_0));
           let pick =
             if pay_life
             then three
             else index (if deluge then "Pay 0 life" else "Discard Opt")
           in
           act t Seat_0 (Choose_option_indices [ pick ])
         | _ -> failwith "Expected additional cost choice");
        if pay_life
        then (
          [%test_eq: int] (life - 3) (I.life t Seat_0);
          if tomb
          then (
            assert ((not pain.tapped) && Zone.equal coin.zone Outside_game);
            assert (Zone.equal spare.zone Hand)))
        else (
          [%test_eq: int] (life - if tomb then 2 else 1) (I.life t Seat_0);
          assert (pain.tapped && Zone.equal coin.zone Battlefield);
          if not deluge then [%test_eq: Zone.t] Graveyard spare.zone))))
;;

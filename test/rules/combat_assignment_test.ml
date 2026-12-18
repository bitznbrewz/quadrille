open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let put t owner ?keywords power toughness name =
  I.put_on_battlefield t ~owner (Cr_rules_test.mk_card ?keywords ~power ~toughness name)
;;

let declare ?walker t attacks =
  I.set_phase t ~active:Seat_0 Declare_attackers;
  (match decision t with
   | Seat_0, Declare_attackers _ -> ()
   | _ -> failwith "Expected attack declaration");
  let attackers =
    List.map attacks ~f:(fun ((a : Cr_object.t), _) ->
      { Action.Attack_assignment.attacker = a.id; defender = Seat_1 })
  in
  act t Seat_0 (Declare_attackers attackers);
  Option.iter walker ~f:(fun (w : Cr_object.t) ->
    match decision t with
    | Seat_0, Choose_options { options; _ } ->
      let i =
        List.find_mapi_exn options ~f:(fun i s ->
          Option.some_if (String.equal s (Cr_object.physical_name w)) i)
      in
      act t Seat_0 (Choose_option_indices [ i ])
    | _ -> failwith "Expected planeswalker attack choice");
  (match until t (fun () -> false) with
   | Seat_1, Declare_blockers _ -> ()
   | _ -> failwith "Expected block declaration");
  let blocks =
    List.concat_map attacks ~f:(fun (a, blockers) ->
      List.map blockers ~f:(fun (b : Cr_object.t) ->
        { Action.Block_assignment.blocker = b.id; attacker = a.id }))
  in
  act t Seat_1 (Declare_blockers blocks)
;;

let damage t = until t (fun () -> Phase.equal (I.phase t) Combat_damage)

let assignment t =
  match damage t with
  | Seat_0, (Choose_options { min_choices = 1; max_choices = 1; options; _ } as prompt) ->
    prompt, List.length options
  | _, prompt ->
    raise_s [%message "Expected damage assignment" (prompt : Action.Prompt_kind.t)]
;;

let at_priority t phase =
  match until t (fun () -> Phase.equal (I.phase t) phase) with
  | Seat_0, Priority _ -> ()
  | _, prompt ->
    raise_s [%message "Expected active player priority" (prompt : Action.Prompt_kind.t)]
;;

let double_block t ?keywords ?(power = 4) ?(toughness = 2) () =
  let a = put t Seat_0 ?keywords power 4 "Attacker" in
  let b = put t Seat_1 1 toughness "Guard" in
  let c = put t Seat_1 1 toughness "Guard" in
  declare t [ a, [ b; c ] ];
  a, b, c
;;

let%test_unit "CR 510.1c/e. All five splits are legal, including all four on either \
               blocker"
  =
  let outcomes =
    List.init 5 ~f:(fun index ->
      let t = engine () in
      let a, b, c = double_block t () in
      let prompt, count = assignment t in
      [%test_eq: int] 5 count;
      List.iter
        [ Seat.Seat_1, [ 0 ]
        ; Seat_0, []
        ; Seat_0, [ 0; 1 ]
        ; Seat_0, [ count ]
        ; Seat_0, [ -1 ]
        ]
        ~f:(fun (seat, indices) ->
          assert (
            Result.is_error
              (Cr_engine.apply_action t seat (Choose_option_indices indices)));
          [%test_eq: Seat.t * Action.Prompt_kind.t] (Seat_0, prompt) (decision t);
          List.iter [ a; b; c ] ~f:(fun o ->
            assert (Zone.equal o.zone Battlefield && o.damage_marked = 0)));
      act t Seat_0 (Choose_option_indices [ index ]);
      (* Only the proposed 2/2 split kills both blockers. *)
      if index = 0 then Cr_rules_test.order_graveyard t Seat_1 2;
      at_priority t Combat_damage;
      [%test_eq: int] 2 a.damage_marked;
      let survivor (o : Cr_object.t) =
        if Zone.equal o.zone Graveyard then -1 else o.damage_marked
      in
      survivor b, survivor c)
  in
  [%test_eq: (int * int) list]
    [ -1, -1; -1, 0; -1, 1; 0, -1; 1, -1 ]
    (List.sort outcomes ~compare:[%compare: int * int])
;;

let%test_unit "CR 510.2. No unblocked or blocked damage until every choice is complete" =
  let t = engine () in
  let unblocked = put t Seat_0 1 1 "Unblocked" in
  let pair () =
    put t Seat_0 4 4 "Attacker", [ put t Seat_1 1 2 "Guard"; put t Seat_1 1 2 "Guard" ]
  in
  let first, second = pair (), pair () in
  declare t [ unblocked, []; first; second ];
  for _ = 1 to 2 do
    let prompt, _ = assignment t in
    [%test_eq: int] 40 (I.life t Seat_1);
    List.iter (I.battlefield t) ~f:(fun o -> [%test_eq: int] 0 o.damage_marked);
    [%test_eq: int] 7 (List.length (I.battlefield t));
    act t Seat_0 (Cr_engine.fallback_action t prompt)
  done;
  Cr_rules_test.order_graveyard t Seat_1 4;
  at_priority t Combat_damage;
  [%test_eq: int] 39 (I.life t Seat_1);
  [%test_eq: int] 4 (List.length (I.graveyard t Seat_1));
  List.iter [ first; second ] ~f:(fun (a, _) -> [%test_eq: int] 2 a.damage_marked)
;;

let%test_unit "CR 510.1c. A vanished blocker cannot receive damage" =
  let t = engine () in
  let rift = I.put_in_hand t ~owner:Seat_0 (card "Cyclonic Rift") in
  let a, b, c = double_block t ~toughness:6 () in
  I.add_mana t Seat_0 (Color U) 2;
  cast t Seat_0 rift ~target:(Permanent b.id);
  settle t;
  [%test_eq: Zone.t] Hand b.zone;
  at_priority t Combat_damage;
  [%test_eq: int] 4 c.damage_marked;
  [%test_eq: int] 1 a.damage_marked;
  [%test_eq: int] 40 (I.life t Seat_1)
;;

let%test_unit "CR 702.19b. Trample can overassign, accounting for damage already marked" =
  let outcomes =
    List.init 4 ~f:(fun i ->
      let t = engine () in
      let a = put t Seat_0 ~keywords:[ Trample ] 5 5 "Trampler" in
      let b = put t Seat_1 ~keywords:[ Indestructible ] 1 4 "Guard" in
      b.damage_marked <- 2;
      declare t [ a, [ b ] ];
      let _, count = assignment t in
      [%test_eq: int] 4 count;
      act t Seat_0 (Choose_option_indices [ i ]);
      at_priority t Combat_damage;
      b.damage_marked, I.life t Seat_1)
  in
  [%test_eq: (int * int) list]
    [ 4, 37; 5, 38; 6, 39; 7, 40 ]
    (List.sort outcomes ~compare:[%compare: int * int])
;;

let%test_unit "CR 702.19b. Nothing must be lethal if trample stays on blockers" =
  List.iter
    [ 0, 0; 1, 2; 2, 2 ]
    ~f:(fun (through, low) ->
      let t = engine () in
      let a = put t Seat_0 ~keywords:[ Trample ] 6 5 "Trampler" in
      let guard () = put t Seat_1 ~keywords:[ Indestructible ] 1 2 "Guard" in
      let b, c = guard (), guard () in
      declare t [ a, [ b; c ] ];
      let choose amount =
        match damage t with
        | Seat_0, Choose_options { options; _ } ->
          let amounts = List.map options ~f:Int.of_string in
          let i =
            List.find_mapi_exn amounts ~f:(fun i n -> Option.some_if (n = amount) i)
          in
          act t Seat_0 (Choose_option_indices [ i ]);
          List.sort amounts ~compare:Int.compare
        | _ -> failwith "Expected damage amount"
      in
      [%test_eq: int list] [ 0; 1; 2 ] (choose through);
      (match through with
       | 0 -> [%test_eq: int list] [ 0; 1; 2; 3; 4; 5; 6 ] (choose low)
       | 1 -> [%test_eq: int list] [ 2; 3 ] (choose low)
       | _ -> ());
      at_priority t Combat_damage;
      [%test_eq: int] low b.damage_marked;
      [%test_eq: int] (6 - through - low) c.damage_marked;
      [%test_eq: int] (40 - through) (I.life t Seat_1))
;;

let%test_unit "CR 702.19f. Ordinary trample assigns everything to the blocker if a \
               planeswalker left"
  =
  let t = engine () in
  let rift = I.put_in_hand t ~owner:Seat_0 (card "Cyclonic Rift") in
  let walker =
    I.put_on_battlefield
      t
      ~owner:Seat_1
      (Cr_rules_test.mk_card ~types:[ Artifact ] "Tezzeret, Master of the Bridge")
  in
  Cr_object.add_counters walker Loyalty 5;
  let a = put t Seat_0 ~keywords:[ Trample ] 5 5 "Trampler" in
  let b = put t Seat_1 ~keywords:[ Indestructible ] 1 2 "Guard" in
  declare ~walker t [ a, [ b ] ];
  I.add_mana t Seat_0 (Color U) 2;
  cast t Seat_0 rift ~target:(Permanent walker.id);
  settle t;
  [%test_eq: Zone.t] Hand walker.zone;
  at_priority t Combat_damage;
  [%test_eq: int] 5 b.damage_marked;
  [%test_eq: int] 40 (I.life t Seat_1)
;;

let%test_unit "CR 510.4. Double strike reassigns against only surviving blockers" =
  let t = engine () in
  let a = put t Seat_0 3 4 "Double striker" in
  Ability_target_test.give t a (Add_keyword Double_strike);
  let b = put t Seat_1 1 2 "Small guard" in
  let c = put t Seat_1 1 5 "Big guard" in
  declare t [ a, [ b; c ] ];
  let prompt, _ = assignment t in
  act t Seat_0 (Cr_engine.fallback_action t prompt);
  at_priority t Combat_damage;
  [%test_eq: Zone.t] Graveyard b.zone;
  [%test_eq: int] 1 c.damage_marked;
  [%test_eq: int] 0 a.damage_marked;
  at_priority t End_combat;
  [%test_eq: int] 4 c.damage_marked;
  [%test_eq: int] 1 a.damage_marked
;;

let%test_unit "CR 510.4. Dress Down between damage steps cannot give a second hit" =
  let t = engine () in
  let dress = I.put_in_hand t ~owner:Seat_1 (from_catalog "Dress Down") in
  let a = put t Seat_0 ~keywords:[ First_strike ] 2 6 "First striker" in
  let b = put t Seat_1 ~keywords:[ First_strike ] 1 6 "Guard" in
  declare t [ a, [ b ] ];
  at_priority t Combat_damage;
  [%test_eq: int * int] (1, 2) (a.damage_marked, b.damage_marked);
  I.add_mana t Seat_1 (Color U) 2;
  pass t Seat_0;
  cast t Seat_1 dress;
  settle t;
  [%test_eq: Zone.t] Battlefield dress.zone;
  at_priority t End_combat;
  [%test_eq: int * int] (1, 2) (a.damage_marked, b.damage_marked)
;;

let%test_unit "CR 510.4. Gaining first strike after the first step still allows regular \
               damage"
  =
  let t = engine () in
  let a = put t Seat_0 ~keywords:[ First_strike ] 1 6 "Scout" in
  let b = put t Seat_1 2 6 "Guard" in
  declare t [ a, [ b ] ];
  at_priority t Combat_damage;
  [%test_eq: int * int] (0, 1) (a.damage_marked, b.damage_marked);
  Ability_target_test.give t b (Add_keyword First_strike);
  at_priority t End_combat;
  [%test_eq: int * int] (2, 1) (a.damage_marked, b.damage_marked)
;;

let%test_unit "CR 510.2. Khârn's prevention suspends after assignment and before priority"
  =
  let t = engine () in
  let a = put t Seat_0 3 8 "Attacker" in
  let k = put t Seat_1 5 1 "Khârn the Betrayer" in
  let b = put t Seat_1 1 2 "Guard" in
  declare t [ a, [ k; b ] ];
  let prompt, _ = assignment t in
  act t Seat_0 (Cr_engine.fallback_action t prompt);
  (match decision t with
   | Seat_1, Choose_options { options; _ } ->
     let i =
       List.find_mapi_exn options ~f:(fun i s ->
         Option.some_if (String.equal s (Seat.to_string Seat_2)) i)
     in
     act t Seat_1 (Choose_option_indices [ i ])
   | _ -> failwith "Expected Khârn's control choice");
  at_priority t Combat_damage;
  [%test_eq: int] 6 a.damage_marked;
  [%test_eq: int] 0 k.damage_marked;
  [%test_eq: Zone.t] Graveyard b.zone;
  [%test_eq: Seat.t] Seat_2 (I.evaluated_object t k.id |> Option.value_exn).controller
;;

let%test_unit "Large power has bounded prompts and a terminating fallback" =
  let t = engine () in
  let _, b, c = double_block t ~power:100_000 ~toughness:100_001 () in
  let rec choose fuel =
    assert (fuel > 0);
    match damage t with
    | Seat_0, (Choose_options { options; _ } as prompt) ->
      assert (List.length options <= 128);
      act t Seat_0 (Cr_engine.fallback_action t prompt);
      choose (fuel - 1)
    | Seat_0, Priority _ -> [%test_eq: int] 100_000 (b.damage_marked + c.damage_marked)
    | _ -> failwith "Expected an assignment or priority after damage"
  in
  choose 32
;;

let%test_unit "CR 509.1g and 510.4. A surviving first-strike blocker still creates a \
               damage step after the attacker leaves"
  =
  List.iter [ false; true ] ~f:(fun early ->
    let t = engine () in
    let a = put t Seat_0 1 7 "Attacker" in
    let other = put t Seat_0 3 7 "Unblocked" in
    let guard =
      put t Seat_1 ~keywords:(if early then [ First_strike ] else []) 1 7 "Guard"
    in
    let rift = I.put_in_hand t ~owner:Seat_1 (card "Cyclonic Rift") in
    declare t [ a, [ guard ]; other, [] ];
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    pass t Seat_0;
    I.add_mana t Seat_1 (Color U) 2;
    cast t Seat_1 rift ~target:(Permanent a.id);
    settle t;
    [%test_eq: Zone.t] Hand a.zone;
    [%test_eq: Zone.t] Battlefield guard.zone;
    at_priority t Combat_damage;
    [%test_eq: int] (if early then 40 else 37) (I.life t Seat_1);
    at_priority t End_combat;
    [%test_eq: int] 37 (I.life t Seat_1);
    [%test_eq: int] 0 guard.damage_marked)
;;

let%test_unit "CR 704.5h. Losing indestructible cannot revive a past deathtouch hit" =
  List.iter [ false; true ] ~f:(fun lethal ->
    let t = engine () in
    let a = put t Seat_0 ~keywords:[ First_strike; Deathtouch ] 1 6 "Viper" in
    let b =
      put t Seat_1 ~keywords:[ Indestructible ] 2 (if lethal then 1 else 4) "Guard"
    in
    let dress = I.put_in_hand t ~owner:Seat_1 (from_catalog "Dress Down") in
    declare t [ a, [ b ] ];
    at_priority t Combat_damage;
    [%test_eq: Zone.t] Battlefield b.zone;
    [%test_eq: int] 1 b.damage_marked;
    I.add_mana t Seat_1 (Color U) 2;
    pass t Seat_0;
    cast t Seat_1 dress;
    settle t;
    [%test_eq: Zone.t] (if lethal then Graveyard else Battlefield) b.zone;
    at_priority t End_combat;
    [%test_eq: int] (if lethal then 0 else 2) a.damage_marked)
;;

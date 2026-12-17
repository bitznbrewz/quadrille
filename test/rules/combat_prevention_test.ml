open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
open Combat_assignment_test

let controller t (obj : Cr_object.t) =
  (I.evaluated_object t obj.id |> Option.value_exn).controller
;;

let donate t ~chooser ~recipient =
  match damage t with
  | seat, (Choose_options { min_choices = 1; max_choices = 1; options; _ } as prompt) ->
    [%test_eq: Seat.t] chooser seat;
    let i =
      List.find_mapi_exn options ~f:(fun i label ->
        Option.some_if (String.equal label (Seat.to_string recipient)) i)
    in
    let action = Action.Choose_option_indices [ i ] in
    assert (Result.is_error (Cr_engine.apply_action t recipient action));
    [%test_eq: Seat.t * Action.Prompt_kind.t] (seat, prompt) (decision t);
    I.check_hidden_info_invariant t;
    act t seat action
  | seat, prompt ->
    raise_s
      [%message "Expected Khârn donation" (seat : Seat.t) (prompt : Action.Prompt_kind.t)]
;;

let%test_unit "CR 510.2, 615.5 and 700.1. Simultaneous hits on Khârn cause one transfer" =
  List.iter [ 1; 2; 3 ] ~f:(fun number ->
    let t = engine () in
    let kharn = put t Seat_0 5 1 "Khârn the Betrayer" in
    let guards = List.init number ~f:(fun _ -> put t Seat_1 1 6 "Guard") in
    declare t [ kharn, guards ];
    if number > 1
    then (
      let prompt, _ = assignment t in
      (* Five damage to the first 1/6 leaves none to divide. All guards hit back. *)
      act t Seat_0 (Cr_engine.fallback_action t prompt));
    donate t ~chooser:Seat_0 ~recipient:Seat_2;
    at_priority t Combat_damage;
    [%test_eq: Seat.t] Seat_2 (controller t kharn);
    [%test_eq: int] 0 kharn.damage_marked;
    [%test_eq: int] 5 (List.sum (module Int) guards ~f:(fun g -> g.damage_marked));
    [%test_eq: string list] [ "Khârn Sigil of Corruption" ] (I.stack_labels t))
;;

let%test_unit "CR 101.4 and 615.5. Simultaneous donations follow turn order even with \
               reversed attackers"
  =
  List.iter [ false; true ] ~f:(fun reverse ->
    let t = engine () in
    let setup defender =
      let a = put t Seat_0 1 10 "Attacker" in
      let kharn = put t defender 5 1 "Khârn the Betrayer" in
      ( { Action.Attack_assignment.attacker = a.id; defender }
      , { Action.Block_assignment.blocker = kharn.id; attacker = a.id }
      , kharn )
    in
    let a1, b1, k1 = setup Seat_1 in
    let a2, b2, k2 = setup Seat_2 in
    I.set_phase t ~active:Seat_0 Declare_attackers;
    (match decision t with
     | Seat_0, Declare_attackers _ -> ()
     | _ -> failwith "Expected attack declaration");
    act t Seat_0 (Declare_attackers (if reverse then [ a2; a1 ] else [ a1; a2 ]));
    List.iter
      [ Seat.Seat_1, b1; Seat_2, b2 ]
      ~f:(fun (expected, block) ->
        match until t (fun () -> false) with
        | seat, Declare_blockers _ ->
          [%test_eq: Seat.t] expected seat;
          act t seat (Declare_blockers [ block ])
        | _ -> failwith "Expected defending player's block");
    donate t ~chooser:Seat_1 ~recipient:Seat_3;
    donate t ~chooser:Seat_2 ~recipient:Seat_0;
    at_priority t Combat_damage;
    [%test_eq: Seat.t] Seat_3 (controller t k1);
    [%test_eq: Seat.t] Seat_0 (controller t k2);
    [%test_eq: int] 2 (List.length (I.stack_labels t)))
;;

let%test_unit "CR 616.1. Khârn's controller chooses between Batwing Brume and The \
               Betrayer"
  =
  let outcomes =
    List.map [ None; Some 0; Some 1 ] ~f:(fun order ->
      let t = engine () in
      let brume = I.put_in_hand t ~owner:Seat_0 (from_catalog "Batwing Brume") in
      let kharn = put t Seat_0 5 1 "Khârn the Betrayer" in
      let guard = put t Seat_1 1 6 "Guard" in
      declare t [ kharn, [ guard ] ];
      Option.iter order ~f:(fun i ->
        I.add_mana t Seat_0 (Color W) 2;
        cast t Seat_0 brume;
        settle t;
        [%test_eq: Zone.t] Graveyard brume.zone;
        match damage t with
        | Seat_0, Choose_options { min_choices = 1; max_choices = 1; options; _ } ->
          [%test_eq: int] 2 (List.length options);
          act t Seat_0 (Choose_option_indices [ i ])
        | _ -> failwith "Expected a choice of prevention effect");
      (match damage t with
       | Seat_0, Choose_options _ -> donate t ~chooser:Seat_0 ~recipient:Seat_2
       | Seat_0, Priority _ -> ()
       | _ -> failwith "Expected donation or combat priority");
      at_priority t Combat_damage;
      [%test_eq: int] 0 kharn.damage_marked;
      [%test_eq: int] (if Option.is_some order then 0 else 5) guard.damage_marked;
      controller t kharn, List.length (I.stack_labels t))
  in
  [%test_eq: Seat.t * int] (Seat_2, 1) (List.hd_exn outcomes);
  [%test_eq: (Seat.t * int) list]
    [ Seat_0, 0; Seat_2, 1 ]
    (List.sort (List.tl_exn outcomes) ~compare:[%compare: Seat.t * int])
;;

let teach t (attacker : Cr_object.t) =
  let teacher =
    I.put_on_battlefield t ~owner:Seat_0 (card "Sokrates, Athenian Teacher")
  in
  Cr_rules_test.Activation_test.activate
    t
    ~target:(Permanent attacker.id)
    teacher
    "Sokratic Dialogue";
  settle t
;;

let draw_order t =
  List.filter_map (Cr_engine.events t) ~f:(fun e ->
    match e.payload with
    | Card_drawn { seat; _ } -> Some seat
    | _ -> None)
;;

let unblocked t (attacker : Cr_object.t) =
  ignore (put t Seat_1 1 2 "Guard" : Cr_object.t);
  (* Go through the actual phase transition. Inspect.set_phase would reset combat state,
     including prevention already created this turn. *)
  (match until t (fun () -> false) with
   | Seat_0, Declare_attackers _ -> ()
   | _ -> failwith "missing attackers");
  act t Seat_0 (Declare_attackers [ { attacker = attacker.id; defender = Seat_1 } ]);
  (match until t (fun () -> false) with
   | Seat_1, Declare_blockers _ -> ()
   | _ -> failwith "missing blockers");
  act t Seat_1 (Declare_blockers [])
;;

let%test_unit "CR 616.1, 121.2c. The affected player can choose Sokratic Dialogue over \
               Batwing Brume"
  =
  List.iter [ false; true ] ~f:(fun draw ->
    let t = engine () in
    let source = put t Seat_0 5 5 "Attacker" in
    let brume = I.put_in_hand t ~owner:Seat_0 (from_catalog "Batwing Brume") in
    teach t source;
    unblocked t source;
    I.add_mana t Seat_0 (Color W) 2;
    cast t Seat_0 brume;
    settle t;
    let before = List.length (draw_order t) in
    let prompt, i =
      match damage t with
      | ( Seat_1
        , (Choose_options { options; min_choices = 1; max_choices = 1; _ } as prompt) ) ->
        [%test_eq: int] 2 (List.length options);
        ( prompt
        , fst
            (List.findi_exn options ~f:(fun _ s ->
               Bool.equal draw (String.is_substring s ~substring:"Sokratic"))) )
      | _ -> failwith "missing defender's prevention choice"
    in
    let action = Action.Choose_option_indices [ i ] in
    assert (Result.is_error (Cr_engine.apply_action t Seat_0 action));
    [%test_eq: Seat.t * Action.Prompt_kind.t] (Seat_1, prompt) (decision t);
    [%test_eq: int] before (List.length (draw_order t));
    act t Seat_1 action;
    at_priority t Combat_damage;
    [%test_eq: int] 40 (I.life t Seat_1);
    [%test_eq: Seat.t list]
      (if draw then [ Seat_0; Seat_0; Seat_1; Seat_1 ] else [])
      (List.drop (draw_order t) before))
;;

let%test_unit "CR 611.2c, 613.1f. Dialogue is granted to the creature and uses its \
               current controller"
  =
  List.iter [ false; true ] ~f:(fun remove ->
    let t = engine () in
    let attacker = put t Seat_2 4 6 "Attacker" in
    teach t attacker;
    Control_elim_test.grant t attacker Seat_0;
    attacker.summoning_sick <- false;
    if remove
    then
      ignore
        (I.put_on_battlefield t ~owner:Seat_2 (from_catalog "Dress Down") : Cr_object.t);
    let before = List.length (draw_order t) in
    unblocked t attacker;
    at_priority t Combat_damage;
    [%test_eq: int] (if remove then 36 else 40) (I.life t Seat_1);
    [%test_eq: Seat.t list]
      (if remove then [] else [ Seat_0; Seat_0; Seat_1; Seat_1 ])
      (List.drop (draw_order t) before))
;;

let%test_unit "CR 121.2c. Nelly draws for the active attacker before her own controller" =
  let t = engine () in
  let attacker = put t Seat_0 2 6 "Attacker" in
  ignore
    (I.put_on_battlefield t ~owner:Seat_2 (card "Nelly Borca, Impulsive Accuser")
     : Cr_object.t);
  let before = List.length (draw_order t) in
  unblocked t attacker;
  at_priority t Combat_damage;
  [%test_eq: string list] [ "Nelly Borca draw" ] (I.stack_labels t);
  settle t;
  [%test_eq: Seat.t list] [ Seat_0; Seat_2 ] (List.drop (draw_order t) before)
;;

let%test_unit "CR 101.4c and 616.1. One defender orders prevention choices for themself \
               and Khârn"
  =
  List.iter [ false; true ] ~f:(fun kharn_first ->
    let t = engine () in
    let taught = put t Seat_0 4 9 "Student" in
    let other = put t Seat_0 2 9 "Other" in
    let kharn = put t Seat_1 5 1 "Khârn the Betrayer" in
    let brume = I.put_in_hand t ~owner:Seat_0 (from_catalog "Batwing Brume") in
    teach t taught;
    declare t [ taught, []; other, [ kharn ] ];
    I.add_mana t Seat_0 (Color W) 2;
    cast t Seat_0 brume;
    settle t;
    let before = List.length (draw_order t) in
    let index options substring =
      List.find_mapi_exn options ~f:(fun i s ->
        Option.some_if (String.is_substring s ~substring) i)
    in
    let order = if kharn_first then [ "Khârn"; "Student" ] else [ "Student"; "Khârn" ] in
    (match damage t with
     | Seat_1, (Choose_options { min_choices = 2; max_choices = 2; options; _ } as prompt)
       ->
       [%test_eq: int] 2 (List.length options);
       let indices = List.map order ~f:(index options) in
       List.iter
         [ Seat.Seat_0, indices; Seat_1, [ 0; 0 ]; Seat_1, [ 0 ] ]
         ~f:(fun (seat, bad) ->
           assert (
             Result.is_error (Cr_engine.apply_action t seat (Choose_option_indices bad)));
           [%test_eq: Seat.t * Action.Prompt_kind.t] (Seat_1, prompt) (decision t));
       act t Seat_1 (Choose_option_indices indices)
     | _, prompt ->
       raise_s
         [%message
           "Expected defender to order two prevention decisions"
             (prompt : Action.Prompt_kind.t)]);
    List.iter order ~f:(fun affected ->
      match damage t with
      | Seat_1, Choose_options { header; min_choices = 1; max_choices = 1; options } ->
        assert (String.is_substring header ~substring:affected);
        [%test_eq: int] 2 (List.length options);
        [%test_eq: int] before (List.length (draw_order t));
        [%test_eq: Seat.t] Seat_1 (controller t kharn);
        let label = if String.equal affected "Student" then "Sokratic" else "Khârn" in
        act t Seat_1 (Choose_option_indices [ index options label ])
      | _, prompt ->
        raise_s [%message "Expected prevention choice" (prompt : Action.Prompt_kind.t)]);
    donate t ~chooser:Seat_1 ~recipient:Seat_2;
    at_priority t Combat_damage;
    [%test_eq: Seat.t] Seat_2 (controller t kharn);
    [%test_eq: int] 40 (I.life t Seat_1);
    [%test_eq: int * int] (0, 0) (other.damage_marked, kharn.damage_marked);
    [%test_eq: Seat.t list]
      [ Seat_0; Seat_0; Seat_1; Seat_1 ]
      (List.drop (draw_order t) before))
;;

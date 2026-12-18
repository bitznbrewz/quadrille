open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let liesa = "Liesa, Shroud of Dusk"

let pair t seat owner name =
  let older = I.put_on_battlefield t ~owner:seat (card name) in
  let newer = I.put_on_battlefield t ~owner ~controller:seat ~tapped:true (card name) in
  older, newer
;;

let tag (obj : Cr_object.t) = sprintf "(#%d)" (Ids.Card_instance_id.to_int obj.id)

let expect_keep ?previous t seat (keep : Cr_object.t) (other : Cr_object.t) =
  let actual, prompt = decision t in
  [%test_eq: Seat.t] seat actual;
  match prompt with
  | Choose_options { header; options; min_choices = 1; max_choices = 1 } ->
    assert (String.is_substring header ~substring:(Cr_object.physical_name keep));
    Option.iter previous ~f:(fun obj ->
      assert (String.is_substring header ~substring:(tag obj)));
    [%test_eq: int] 2 (List.length options);
    let index (obj : Cr_object.t) =
      List.findi options ~f:(fun _ s -> String.is_substring s ~substring:(tag obj))
      |> Option.value_exn
      |> fst
    in
    assert (index keep <> index other);
    List.iter [ keep; other ] ~f:(fun obj ->
      [%test_eq: Zone.t] Battlefield obj.zone;
      let label = List.nth_exn options (index obj) in
      assert (String.is_substring label ~substring:(Seat.to_string obj.owner));
      assert (
        String.is_substring label ~substring:(if obj.tapped then "tapped" else "untapped")));
    prompt, index keep
  | _ -> raise_s [%message "No legend choice" (prompt : Action.Prompt_kind.t)]
;;

let choose t seat i = act t seat (Choose_option_indices [ i ])

let%test_unit "CR 704.5j: either copy can stay, including the older copy of a legend" =
  List.iter [ false; true ] ~f:(fun keep_new ->
    let t = engine () in
    let older, newer = pair t Seat_0 Seat_1 liesa in
    let keep, lose = if keep_new then newer, older else older, newer in
    let prompt, i = expect_keep t Seat_0 keep lose in
    List.iter
      [ Seat.Seat_1, [ i ]; Seat_0, []; Seat_0, [ 2 ]; Seat_0, [ 1; 0 ] ]
      ~f:(fun (seat, indices) ->
        assert (
          Result.is_error (Cr_engine.apply_action t seat (Choose_option_indices indices)));
        [%test_eq: Seat.t * Action.Prompt_kind.t] (Seat_0, prompt) (decision t);
        assert ((not older.tapped) && newer.tapped);
        [%test_eq: Zone.t * Zone.t] (Battlefield, Battlefield) (older.zone, newer.zone));
    choose t Seat_0 i;
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    [%test_eq: Zone.t] Battlefield keep.zone;
    [%test_eq: Zone.t] Graveyard lose.zone;
    assert (
      List.exists (I.graveyard t lose.owner) ~f:(fun o ->
        Ids.Card_instance_id.equal o.id lose.id));
    assert (
      not
        (List.exists (Cr_engine.events t) ~f:(fun e ->
           match e.payload with
           | Permanent_destroyed _ -> true
           | _ -> false))))
;;

let%test_unit "CR 101.4, 704.3: APNAP choices use current control and precede every \
               departure"
  =
  let t = engine ~active:Seat_2 () in
  let a, b = pair t Seat_2 Seat_1 liesa in
  let c = I.put_on_battlefield t ~owner:Seat_0 (card liesa) in
  let d = I.put_on_battlefield t ~owner:Seat_3 (card liesa) in
  Control_elim_test.grant t d Seat_0;
  let _, i = expect_keep t Seat_2 a b in
  choose t Seat_2 i;
  let _, i = expect_keep t Seat_0 ~previous:a d c in
  [%test_eq: Zone.t] Battlefield b.zone;
  choose t Seat_0 i;
  ignore (priority t Seat_2 : Action.Legal_choice.t list);
  [%test_eq: Zone.t list]
    [ Battlefield; Graveyard; Graveyard; Battlefield ]
    [ a.zone; b.zone; c.zone; d.zone ]
;;

let%test_unit "CR 704.3, 704.5g,j, 704.7: keeping a doomed legend does not save it" =
  List.iter [ false; true ] ~f:(fun keep_doomed ->
    let t = engine () in
    let a, b = pair t Seat_0 Seat_1 liesa in
    a.damage_marked <- 5;
    let _, i =
      if keep_doomed then expect_keep t Seat_0 a b else expect_keep t Seat_0 b a
    in
    choose t Seat_0 i;
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    [%test_eq: Zone.t] Graveyard a.zone;
    [%test_eq: Zone.t] (if keep_doomed then Graveyard else Battlefield) b.zone;
    [%test_eq: int] 1 (List.length (I.graveyard t Seat_0));
    [%test_eq: int]
      1
      (List.count (Cr_engine.events t) ~f:(fun e ->
         match e.payload with
         | Permanent_destroyed { card_id; _ } -> Ids.Card_instance_id.equal card_id a.id
         | _ -> false)))
;;

let%test_unit "CR 704.5j, 702.12: indestructible and a simultaneous dying witness" =
  let t = engine () in
  let name = "Tajic, Blade of the Legion" in
  let a = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name) in
  let b = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name) in
  let witness = I.put_on_battlefield t ~owner:Seat_1 (card "Goblin Sharpshooter") in
  witness.damage_marked <- 1;
  let _, i = expect_keep t Seat_0 a b in
  [%test_eq: Zone.t] Battlefield witness.zone;
  choose t Seat_0 i;
  [%test_eq: Zone.t list]
    [ Battlefield; Graveyard; Graveyard ]
    [ a.zone; b.zone; witness.zone ];
  (* Sharpshooter sees both itself and the other creature die. *)
  Cr_rules_test.order_triggers t Seat_1 2;
  [%test_eq: int]
    2
    (List.count (I.stack_entries t) ~f:(fun e ->
       Ids.Card_instance_id.equal e.source_card_id witness.id))
;;

let%test_unit "CR 903.9a: a stolen commander goes to its owner after the controller's \
               legend choice"
  =
  let t, commander = Commander_zones_test.setup ~stolen:true () in
  let copy = I.put_on_battlefield t ~owner:Seat_2 (card liesa) in
  let _, i = expect_keep t Seat_2 copy commander in
  choose t Seat_2 i;
  Commander_zones_test.owner_choice
    t
    commander
    ~before:Graveyard
    ~alternative:"Leave in graveyard";
  Commander_zones_test.answer t ~return:true;
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  [%test_eq: Zone.t * Zone.t] (Battlefield, Command) (copy.zone, commander.zone)
;;

let%test_unit "CR 702.26b, 704.5j: phased and opposing legends do not conflict" =
  let t = engine () in
  let _, b = pair t Seat_0 Seat_1 liesa in
  b.phased_out <- true;
  ignore (I.put_on_battlefield t ~owner:Seat_1 (card liesa) : Cr_object.t);
  ignore (priority t Seat_0 : Action.Legal_choice.t list)
;;

let%test_unit "CR 101.4c: a single controller orders two legend decisions, including a \
               trio"
  =
  let t = engine () in
  let a, b = pair t Seat_0 Seat_1 liesa in
  let c, d = pair t Seat_0 Seat_3 "Zedruu the Greathearted" in
  let e = I.put_on_battlefield t ~owner:Seat_0 (card liesa) in
  let i =
    match decision t with
    | Seat_0, Choose_options { options; min_choices = 2; max_choices = 2; _ } ->
      List.findi_exn options ~f:(fun _ s -> String.is_substring s ~substring:"Zedruu")
      |> fst
    | _ -> failwith "missing decision order"
  in
  assert (
    Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ i; i ])));
  act t Seat_0 (Choose_option_indices [ i; 1 - i ]);
  let _, i = expect_keep t Seat_0 c d in
  choose t Seat_0 i;
  [%test_eq: Zone.t] Battlefield d.zone;
  (match decision t with
   | Seat_0, Choose_options { options; min_choices = 1; max_choices = 1; _ } ->
     [%test_eq: int] 3 (List.length options);
     let j, _ =
       List.findi_exn options ~f:(fun _ s -> String.is_substring s ~substring:(tag b))
     in
     choose t Seat_0 j
   | _ -> failwith "missing three-way legend choice");
  Cr_rules_test.order_graveyard t Seat_0 2;
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  [%test_eq: Zone.t list]
    [ Graveyard; Battlefield; Battlefield; Graveyard; Graveyard ]
    [ a.zone; b.zone; c.zone; d.zone; e.zone ]
;;

let%test_unit "CR 704.3, 800.4a: lethal damage and a control grant ending on departure" =
  List.iter [ false; true ] ~f:(fun lethal ->
    let t = engine () in
    let own = I.put_on_battlefield t ~owner:Seat_0 (card liesa) in
    let lent = I.put_on_battlefield t ~owner:Seat_0 (card liesa) in
    Control_elim_test.grant t lent Seat_1;
    [%test_eq: Seat.t] Seat_1 lent.controller;
    if lethal then own.damage_marked <- 5;
    I.set_life t Seat_1 0;
    (* The two legends had distinct controllers at the initial check. The next check only
       sees a conflict when both survived that first event. *)
    if not lethal
    then (
      let _, i = expect_keep t Seat_0 lent own in
      choose t Seat_0 i);
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    assert (not (I.is_alive t Seat_1));
    [%test_eq: Seat.t] Seat_0 lent.controller;
    [%test_eq: Zone.t * Zone.t] (Graveyard, Battlefield) (own.zone, lent.zone))
;;

let%test_unit "CR 704.3 and 800.4d: a creature dies with its owner, only a survivor's \
               trigger stacks"
  =
  let t = engine () in
  let lost = I.put_on_battlefield t ~owner:Seat_1 (card "Goblin Sharpshooter") in
  let live =
    I.put_on_battlefield t ~owner:Seat_0 ~tapped:true (card "Goblin Sharpshooter")
  in
  lost.damage_marked <- 1;
  I.set_life t Seat_1 0;
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  [%test_eq: Zone.t] Outside_game lost.zone;
  [%test_eq: Ids.Card_instance_id.t list]
    [ live.id ]
    (List.map (I.stack_entries t) ~f:(fun i -> i.source_card_id));
  settle t;
  assert (not live.tapped)
;;

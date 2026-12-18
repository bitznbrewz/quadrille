open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let hand_ids t = List.map (I.hand t Seat_0) ~f:(fun o -> o.id)
let add_opt t = I.put_in_hand t ~owner:Seat_0 (card "Opt")

let discard_index options (obj : Cr_object.t) =
  let suffix = sprintf "(#%d)" (Ids.Card_instance_id.to_int obj.id) in
  List.findi options ~f:(fun _ option -> String.is_suffix option ~suffix)
  |> Option.value_exn ~message:("Missing discard choice for " ^ Cr_object.physical_name obj)
  |> fst
;;

(* Pass end-step priority, and any priority opened by a cleanup trigger. Stop on the next
   real decision or before the next player acts. *)
let cleanup_options t ~count =
  match until t (fun () -> not (Seat.equal (I.active_seat t) Seat_0)) with
  | Seat_0, Choose_options { min_choices; max_choices; options; _ } ->
    [%test_eq: Phase.t] Cleanup (I.phase t);
    [%test_eq: int] count min_choices;
    [%test_eq: int] count max_choices;
    [%test_eq: int] (List.length (I.hand t Seat_0)) (List.length options);
    assert (not (List.contains_dup options ~compare:String.compare));
    List.iter (I.hand t Seat_0) ~f:(fun obj -> ignore (discard_index options obj : int));
    options
  | seat, prompt ->
    raise_s
      [%message
        "Expected a cleanup discard" (seat : Seat.t) (prompt : Action.Prompt_kind.t)]
;;

let next_upkeep t =
  match until t (fun () -> not (Seat.equal (I.active_seat t) Seat_0)) with
  | Seat_1, Priority _ -> [%test_eq: Phase.t] Upkeep (I.phase t)
  | seat, prompt ->
    raise_s
      [%message
        "Unexpected intervening decision" (seat : Seat.t) (prompt : Action.Prompt_kind.t)]
;;

let%test_unit "CR 514.1 and 701.9b let only the active player choose the eighth card to \
               discard"
  =
  List.iter [ true; false ] ~f:(fun discard_opt ->
    let t = engine ~phase:End_step () in
    let other = List.hd_exn (I.hand t Seat_0) in
    let opt = add_opt t in
    let off_turn = I.put_in_hand t ~owner:Seat_1 (card "Opt") in
    let dropped, kept = if discard_opt then opt, other else other, opt in
    let before = hand_ids t in
    let options = cleanup_options t ~count:1 in
    [%test_eq: int] 8 (List.length before);
    [%test_eq: Ids.Card_instance_id.t list] before (hand_ids t);
    assert (List.is_empty (I.stack_entries t));
    assert (List.is_empty (I.graveyard t Seat_0));
    let own = Cr_engine.project_for_seat t Seat_0 in
    [%test_eq: int] 8 (List.length own.my_hand);
    let opponent = Cr_engine.project_for_seat t Seat_1 in
    assert (List.is_empty opponent.privately_revealed_to_me);
    I.check_hidden_info_invariant t;
    let index = discard_index options dropped in
    let pending = I.pending_prompt t in
    List.iter
      [ Seat.Seat_1, [ index ]; Seat_0, []; Seat_0, [ 8 ] ]
      ~f:(fun (seat, indices) ->
        assert (
          Result.is_error (Cr_engine.apply_action t seat (Choose_option_indices indices)));
        [%test_eq: (Seat.t * Action.Prompt_kind.t) option] pending (I.pending_prompt t);
        [%test_eq: Ids.Card_instance_id.t list] before (hand_ids t));
    act t Seat_0 (Choose_option_indices [ index ]);
    (* There is no priority during an ordinary cleanup. *)
    ignore (priority t Seat_1 : Action.Legal_choice.t list);
    [%test_eq: Phase.t] Upkeep (I.phase t);
    [%test_eq: Zone.t] Graveyard dropped.zone;
    [%test_eq: Zone.t] Hand kept.zone;
    [%test_eq: Zone.t] Hand off_turn.zone;
    [%test_eq: int] 7 (List.length (I.hand t Seat_0));
    [%test_eq: int] 8 (List.length (I.hand t Seat_1)))
;;

let%test_unit "CR 514.2 waits for discard before ending Giant Growth and removing damage \
               simultaneously"
  =
  let t = engine ~phase:End_step () in
  let bears = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Grizzly Bears") in
  (* Model the already-resolved +3/+3 from Giant Growth. Three damage would be lethal if
     the bonus expired before the damage was removed. *)
  I.add_continuous_effect
    t
    { id = 5142
    ; source_id = None
    ; source_controller = Seat_0
    ; timestamp = 5142
    ; duration = Until_end_of_turn
    ; filter = Specific bears.id
    ; modification = Modify_pt (3, 3)
    ; from_static_ability = false
    };
  bears.damage_marked <- 3;
  let power () =
    I.evaluated_object t bears.id
    |> Option.value_exn
    |> Evaluated_characteristics.effective_power
  in
  let opt = add_opt t in
  let options = cleanup_options t ~count:1 in
  [%test_eq: int] 5 (power ());
  [%test_eq: int] 3 bears.damage_marked;
  act t Seat_0 (Choose_option_indices [ discard_index options opt ]);
  next_upkeep t;
  [%test_eq: Zone.t] Battlefield bears.zone;
  [%test_eq: int] 2 (power ());
  [%test_eq: int] 0 bears.damage_marked
;;

let%test_unit "CR 514.1 applies each hand-size modifier to the right player" =
  List.iter
    [ Seat.Seat_0, "Reliquary Tower", 9, 0
    ; Seat_1, "Reliquary Tower", 9, 2
    ; Seat_1, "Folio of Fancies", 9, 0
    ; Seat_0, "Twenty-Toed Toad", 20, 0
    ; Seat_0, "Twenty-Toed Toad", 21, 1
    ]
    ~f:(fun (owner, name, size, excess) ->
      let t = engine ~phase:End_step () in
      ignore (I.put_on_battlefield t ~owner (from_catalog name) : Cr_object.t);
      let added = List.init (size - 7) ~f:(fun _ -> add_opt t) in
      if excess > 0
      then (
        let options = cleanup_options t ~count:excess in
        let indices = List.take added excess |> List.map ~f:(discard_index options) in
        act t Seat_0 (Choose_option_indices indices));
      next_upkeep t;
      [%test_eq: int] (size - excess) (List.length (I.hand t Seat_0));
      [%test_eq: int] excess (List.length (I.graveyard t Seat_0)))
;;

let%test_unit "CR 514.3a Bloodchief Ascension waits until after the chosen card enters \
               the graveyard"
  =
  let t = engine ~phase:End_step () in
  let ascension = I.put_on_battlefield t ~owner:Seat_1 (card "Bloodchief Ascension") in
  Cr_object.add_counters ascension Quest 3;
  let opt = add_opt t in
  let options = cleanup_options t ~count:1 in
  assert (List.is_empty (I.stack_entries t));
  act t Seat_0 (Choose_option_indices [ discard_index options opt ]);
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  [%test_eq: Phase.t] Cleanup (I.phase t);
  [%test_eq: Zone.t] Graveyard opt.zone;
  [%test_eq: string list] [ "Bloodchief drain 2" ] (I.stack_labels t);
  (match until t (fun () -> false) with
   | Seat_1, Choose_options { options = "Accept" :: _; _ } ->
     act t Seat_1 (Choose_option_indices [ 0 ])
   | _ -> failwith "Expected the Ascension controller's optional drain");
  next_upkeep t;
  [%test_eq: int] 38 (I.life t Seat_0);
  [%test_eq: int] 42 (I.life t Seat_1)
;;

let%test_unit "CR 514.3a Khârn draws after Reins expires and another cleanup asks for \
               two cards"
  =
  let t = engine () in
  let kharn = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Khârn the Betrayer") in
  Control_change_test.reins t;
  let controller () = (I.evaluated_object t kharn.id |> Option.value_exn).controller in
  [%test_eq: Seat.t] Seat_0 (controller ());
  let opt = add_opt t in
  I.set_phase t ~active:Seat_0 End_step;
  let first = cleanup_options t ~count:1 in
  [%test_eq: Seat.t] Seat_0 (controller ());
  act t Seat_0 (Choose_option_indices [ discard_index first opt ]);
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  [%test_eq: Phase.t] Cleanup (I.phase t);
  [%test_eq: Seat.t] Seat_1 (controller ());
  [%test_eq: string list] [ "Khârn Sigil of Corruption" ] (I.stack_labels t);
  let second = cleanup_options t ~count:2 in
  assert (List.is_empty (I.stack_entries t));
  let hand = I.hand t Seat_0 in
  [%test_eq: int] 9 (List.length hand);
  List.iter
    [ [ 0 ]; [ 0; 0 ]; [ 0; 1; 2 ]; [ 0; 9 ] ]
    ~f:(fun indices ->
      assert (
        Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices indices)));
      [%test_eq: int] 9 (List.length (I.hand t Seat_0)));
  let picks = [ List.hd_exn hand; List.last_exn hand ] in
  act t Seat_0 (Choose_option_indices (List.map picks ~f:(discard_index second)));
  next_upkeep t;
  [%test_eq: int] 7 (List.length (I.hand t Seat_0));
  List.iter picks ~f:(fun obj -> [%test_eq: Zone.t] Graveyard obj.zone)
;;

let%test_unit "CR 613.11. The newest applicable hand size effect wins" =
  List.iter [ false; true ] ~f:(fun finite ->
    let t = engine ~phase:End_step () in
    let two = [ "Reliquary Tower"; "Twenty-Toed Toad" ] in
    List.iter
      (if finite then two else List.rev two)
      ~f:(fun name ->
        ignore (I.put_on_battlefield t ~owner:Seat_0 (from_catalog name) : Cr_object.t));
    let added = List.init 14 ~f:(fun _ -> add_opt t) in
    if finite
    then (
      let options = cleanup_options t ~count:1 in
      act t Seat_0 (Choose_option_indices [ discard_index options (List.hd_exn added) ]));
    next_upkeep t;
    [%test_eq: int] (if finite then 20 else 21) (List.length (I.hand t Seat_0)))
;;

let%test_unit "CR 613.11. Sea Gate Restoration and Toad also use timestamp order" =
  List.iter [ false; true ] ~f:(fun finite ->
    let t = engine () in
    let toad () =
      ignore
        (I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Twenty-Toed Toad")
         : Cr_object.t)
    in
    if not finite then toad ();
    let gate = I.put_in_hand t ~owner:Seat_0 (from_catalog "Sea Gate Restoration") in
    I.add_mana t Seat_0 (Color U) 7;
    cast t Seat_0 gate;
    settle t;
    [%test_eq: int] 15 (List.length (I.hand t Seat_0));
    if finite then toad ();
    let added = List.init 7 ~f:(fun _ -> add_opt t) in
    I.set_phase t ~active:Seat_0 End_step;
    if finite
    then (
      let options = cleanup_options t ~count:2 in
      let picks = List.rev (List.take added 2) in
      act t Seat_0 (Choose_option_indices (List.map picks ~f:(discard_index options)));
      let ids = List.map ~f:(fun (o : Cr_object.t) -> o.id) in
      [%test_eq: Ids.Card_instance_id.t list]
        (ids (picks @ [ gate ]))
        (ids (I.graveyard t Seat_0)));
    next_upkeep t;
    [%test_eq: int] (if finite then 20 else 22) (List.length (I.hand t Seat_0)))
;;

let%test_unit "CR 613.7m and 613.11. One controller orders conflicting limits returning \
               together"
  =
  List.iter [ false; true ] ~f:(fun finite ->
    let t = engine ~active:Seat_1 () in
    (* A donated Folio lets Grasp exile two cards owned by the same player. *)
    let toad = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Twenty-Toed Toad") in
    let folio =
      I.put_on_battlefield
        t
        ~owner:Seat_0
        ~controller:Seat_2
        (from_catalog "Folio of Fancies")
    in
    let grasp = I.put_in_hand t ~owner:Seat_1 (card "Grasp of Fate") in
    let gift = I.put_in_hand t ~owner:Seat_1 (from_catalog "Generous Gift") in
    I.add_mana t Seat_1 (Color W) 6;
    cast t Seat_1 grasp;
    for _ = 1 to 2 do
      match until t (fun () -> false) with
      | Seat_1, Choose_options { options = [ _ ]; _ } ->
        act t Seat_1 (Choose_option_indices [ 0 ])
      | _ -> failwith "Expected Grasp's target for each opponent"
    done;
    settle t;
    assert (Zone.equal toad.zone Exile && Zone.equal folio.zone Exile);
    cast t Seat_1 gift ~target:(Permanent grasp.id);
    (match until t (fun () -> List.is_empty (I.stack_entries t)) with
     | ( Seat_0
       , (Choose_options { min_choices = 2; max_choices = 2; options; header } as prompt)
       ) ->
       assert (String.is_substring header ~substring:"oldest first");
       List.iter
         [ Seat.Seat_1, [ 0; 1 ]; Seat_0, [ 1; 1 ]; Seat_0, [ 0 ] ]
         ~f:(fun (seat, indices) ->
           assert (
             Result.is_error
               (Cr_engine.apply_action t seat (Choose_option_indices indices)));
           [%test_eq: Seat.t * Action.Prompt_kind.t] (Seat_0, prompt) (decision t);
           assert (Zone.equal toad.zone Exile && Zone.equal folio.zone Exile);
           assert (not (List.exists (I.battlefield t) ~f:(fun obj -> obj.is_token))));
       let index (o : Cr_object.t) =
         List.findi_exn options ~f:(fun _ label ->
           String.is_substring label ~substring:(Cr_object.physical_name o))
         |> fst
       in
       let order = if finite then [ folio; toad ] else [ toad; folio ] in
       act t Seat_0 (Choose_option_indices (List.map order ~f:index))
     | _ -> failwith "Expected the returning permanents' controller to order timestamps");
    settle t;
    [%test_eq: int] 1 (List.count (I.battlefield t) ~f:(fun obj -> obj.is_token));
    assert (Seat.equal toad.controller Seat_0 && Seat.equal folio.controller Seat_0);
    [%test_eq: bool] finite (toad.timestamp > folio.timestamp);
    let added = List.init 14 ~f:(fun _ -> add_opt t) in
    I.set_phase t ~active:Seat_0 End_step;
    if finite
    then (
      let options = cleanup_options t ~count:1 in
      act t Seat_0 (Choose_option_indices [ discard_index options (List.hd_exn added) ]));
    next_upkeep t;
    [%test_eq: int] (if finite then 20 else 21) (List.length (I.hand t Seat_0)))
;;

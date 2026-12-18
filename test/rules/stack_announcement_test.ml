open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test

let battlefield t owner name = I.put_on_battlefield t ~owner (from_catalog name)
let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)

let stack_line t seat =
  let v = Cr_engine.project_for_seat t seat in
  let lines = String.split_lines (View.Seat_view.to_prompt_text v) in
  let index, _ =
    List.findi_exn lines ~f:(fun _ s -> String.equal s "STACK (top first):")
  in
  List.nth_exn lines (index + 1)
;;

let check t name parts =
  List.iter (I.seats t) ~f:(fun seat ->
    let line = stack_line t seat in
    List.iter (name :: parts) ~f:(fun substring ->
      if not (String.is_substring line ~substring)
      then raise_s [%message "Missing announcement" (line : string) (substring : string)]))
;;

let%test_unit "CR 601.2b. Opponents know the modes before deciding whether to counter" =
  List.iter [ "artifacts"; "creatures" ] ~f:(fun mode ->
    let t = engine () in
    let counter = I.put_in_hand t ~owner:Seat_1 (from_catalog "Counterspell") in
    I.add_mana t Seat_1 (Color U) 2;
    let ring = battlefield t Seat_1 "Sol Ring" in
    let bears = battlefield t Seat_1 "Grizzly Bears" in
    Simultaneous_exile_test.farewell t [ mode ];
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    pass t Seat_0;
    let sid = (List.hd_exn (I.stack_entries t)).stack_id in
    assert (
      Option.is_some (cast_index ~target:(Stack_item sid) (priority t Seat_1) counter));
    check t "Farewell" [ mode ];
    settle t;
    [%test_eq: bool] (String.equal mode "artifacts") (Zone.equal ring.zone Exile);
    [%test_eq: bool] (String.equal mode "creatures") (Zone.equal bears.zone Exile))
;;

let%test_unit "CR 601.2c-d. The damage division is public and identical names have \
               distinct choices"
  =
  List.iter [ false; true ] ~f:(fun split ->
    let t = engine () in
    let left = battlefield t Seat_1 "Colossal Dreadmaw" in
    let a = battlefield t Seat_1 "Grizzly Bears" in
    let b = battlefield t Seat_2 "Grizzly Bears" in
    I.add_mana t Seat_0 (Color R) 1;
    cast t Seat_0 (hand t "Forked Bolt") ~target:(Permanent left.id);
    let label = sprintf "Grizzly Bears (#%d)" (Ids.Card_instance_id.to_int b.id) in
    A.choose t [ (if split then label else "Deal 2") ];
    let id (o : Cr_object.t) = Ids.Card_instance_id.to_string o.id in
    check
      t
      "Forked Bolt"
      (if split then [ "1 damage each"; id left; id b ] else [ "2 damage"; id left ]);
    settle t;
    [%test_eq: int] (if split then 1 else 2) left.damage_marked;
    [%test_eq: int] 0 a.damage_marked;
    [%test_eq: int] (Bool.to_int split) b.damage_marked)
;;

let%test_unit "CR 107.3, 601.2b. X includes zero and additional life costs" =
  List.iter [ 0; 2 ] ~f:(fun x ->
    let t = engine () in
    I.add_mana t Seat_0 (Color B) 4;
    cast t Seat_0 (hand t "Exsanguinate");
    let label = sprintf "X = %d" x in
    A.choose t [ label ];
    check t "Exsanguinate" [ label ];
    settle t;
    [%test_eq: int] (40 - x) (I.life t Seat_1));
  let t = engine () in
  I.add_mana t Seat_0 (Color B) 3;
  cast t Seat_0 (hand t "Toxic Deluge");
  A.choose t [ "Pay 4 life" ];
  check t "Toxic Deluge" [ "X = 4" ];
  settle t
;;

let%test_unit "CR 602.2b. X remains public when the source leaves as a cost" =
  let t = engine () in
  let vault = battlefield t Seat_0 "Treasure Vault" in
  I.add_mana t Seat_0 Colorless 4;
  A.activate t vault "Create X Treasure";
  A.choose t [ "X = 2" ];
  assert (Zone.equal vault.zone Graveyard);
  check t "Treasure Vault" [ "X = 2" ];
  settle t
;;

let%test_unit "A promised gift is public without making its recipient a target" =
  let t = engine () in
  I.add_mana t Seat_0 (Color W) 2;
  cast t Seat_0 (hand t "Dawn's Truce");
  A.choose t [ Seat.to_string Seat_2 ];
  check t "Dawn's Truce" [ "Gift to " ^ Seat.to_string Seat_2 ];
  assert (Option.is_none (List.hd_exn (I.stack_entries t)).target);
  settle t
;;

let%test_unit "A targeted mode publishes the same two permanents to every observer" =
  let t = engine () in
  let a = battlefield t Seat_1 "Grizzly Bears" in
  let b = battlefield t Seat_2 "Colossal Dreadmaw" in
  I.add_mana t Seat_0 (Color R) 2;
  cast t Seat_0 (hand t "Untimely Malfunction");
  A.choose t [ "can't block" ];
  A.choose t [ "Grizzly Bears"; "Colossal Dreadmaw" ];
  let item = List.hd_exn (I.stack_entries t) in
  [%test_eq: Action.Target.t list]
    [ Permanent a.id; Permanent b.id ]
    (View.Stack_entry_view.targets item);
  List.iter (I.seats t) ~f:(fun seat ->
    let v = Cr_engine.project_for_seat t seat in
    [%test_eq: View.Stack_entry_view.t list] [ item ] v.stack);
  check
    t
    "Untimely Malfunction"
    [ "can't block"; Ids.Card_instance_id.to_string a.id; Ids.Card_instance_id.to_string b.id ];
  settle t;
  assert (
    Option.exists (I.evaluated_object t a.id) ~f:(fun ev -> ev.cant_block)
    && Option.exists (I.evaluated_object t b.id) ~f:(fun ev -> ev.cant_block))
;;

let%test_unit "Old stack JSON and sexps still decode with just one target" =
  let module Entry = View.Stack_entry_view in
  let t = engine () in
  let a = battlefield t Seat_1 "Grizzly Bears" in
  I.add_mana t Seat_0 (Color R) 1;
  cast t Seat_0 (hand t "Lightning Bolt") ~target:(Permanent a.id);
  let item = List.hd_exn (I.stack_entries t) in
  let old k =
    not (String.equal k "announcements" || String.equal k "additional_targets")
  in
  (match Entry.yojson_of_t item with
   | `Assoc kvs ->
     [%test_eq: Entry.t]
       item
       (Entry.t_of_yojson (`Assoc (List.filter kvs ~f:(fun (k, _) -> old k))))
   | _ -> assert false);
  (match Entry.sexp_of_t item with
   | List kvs ->
     let keep = function
       | Sexp.List (Atom k :: _) -> old k
       | _ -> assert false
     in
     [%test_eq: Entry.t] item (Entry.t_of_sexp (List (List.filter kvs ~f:keep)))
   | _ -> assert false);
  [%test_eq: Action.Target.t list] [ Permanent a.id ] (Entry.targets item);
  [%test_eq: string] item.card_name (Entry.label item);
  settle t
;;

let%test_unit "Disguise announces a face-down creature, without the printed name or \
               overload"
  =
  let t = engine () in
  let obj = hand t "Coveted Falcon" in
  I.add_mana t Seat_0 Colorless 3;
  A.activate t obj "Disguise";
  assert (Option.is_none (snd (List.hd_exn (I.stack_entries_with_faces t))));
  List.iter (I.seats t) ~f:(fun seat ->
    let entry = List.hd_exn (Cr_engine.project_for_seat t seat).stack in
    [%test_eq: string] "Face-down creature — Disguise" (View.Stack_entry_view.label entry);
    [%test_eq: string] "Ward {2}" entry.oracle_text);
  settle t;
  assert obj.face_down
;;

let%test_unit "An activated ability identifies Harnfel while its front face stays Birgi" =
  let t = engine () in
  let obj = hand t Face_timing_test.birgi in
  let discard = hand t "Grizzly Bears" in
  I.add_mana t Seat_0 (Color R) 5;
  A.activate t obj "Harnfel";
  settle t;
  A.activate t obj "Discard a card";
  A.choose t [ "Grizzly Bears" ];
  check t "Harnfel, Horn of Bounty" [ "Discard a card" ];
  [%test_eq: string] Face_timing_test.birgi (Cr_object.physical_name obj);
  settle t;
  assert (Zone.equal discard.zone Graveyard)
;;

let%test_unit "Untimely Malfunction distinguishes two creatures with the same name" =
  let open Storm_test in
  let t, spell = prepare () in
  let a = battlefield t Seat_1 "Grizzly Bears" in
  let b = battlefield t Seat_2 "Grizzly Bears" in
  let trick = hand t Seat_0 "Untimely Malfunction" in
  I.add_mana t Seat_0 (Color R) 2;
  cast t Seat_0 spell ~target:(Player Seat_3);
  pick t "Seat_2";
  cast t Seat_0 trick;
  choose t "Redirect";
  choose t copy;
  ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
  choose t (sprintf "Grizzly Bears (#%d)" (Ids.Card_instance_id.to_int b.id));
  [%test_eq: Action.Target.t option]
    (Some (Permanent b.id))
    (List.hd_exn (I.stack_entries t)).target;
  settle t;
  [%test_eq: int * int] (0, 1) (a.damage_marked, b.damage_marked)
;;

let%test_unit "CR 601.2b. Announce the additional cost without naming a discarded card" =
  List.iter [ false; true ] ~f:(fun pay ->
    let t = engine () in
    let victim = battlefield t Seat_1 "Grizzly Bears" in
    let discard = hand t "Opt" in
    I.add_mana t Seat_0 (Color B) 2;
    cast t Seat_0 ~target:(Permanent victim.id) (hand t "Bitter Triumph");
    A.choose t [ (if pay then "Pay 3 life" else "Discard Opt") ];
    [%test_eq: int] (if pay then 37 else 40) (I.life t Seat_0);
    [%test_eq: Zone.t] (if pay then Hand else Graveyard) discard.zone;
    check t "Bitter Triumph" [ (if pay then "Pay 3 life" else "Discard a card") ];
    assert (not (String.is_substring (stack_line t Seat_1) ~substring:"Opt"));
    settle t)
;;

let%test_unit "CR 118.9a. Exsanguinate X = 0 from hand or for life with Citadel" =
  List.iter [ true; false ] ~f:(fun citadel ->
    let t = engine () in
    ignore (battlefield t Seat_0 "Bolas's Citadel" : Cr_object.t);
    let obj =
      if citadel then Face_timing_test.top t "Exsanguinate" else hand t "Exsanguinate"
    in
    if not citadel then I.add_mana t Seat_0 (Color B) 2;
    cast t Seat_0 obj;
    [%test_eq: int] (if citadel then 38 else 40) (I.life t Seat_0);
    check t "Exsanguinate" [ "X = 0" ];
    [%test_eq: bool]
      citadel
      (String.is_substring (stack_line t Seat_1) ~substring:"Citadel");
    settle t)
;;

let%test_unit "CR 118.9b-d. Fierce Guardianship can still pay its mana cost, including \
               taxes"
  =
  List.iter [ false; true ] ~f:(fun taxed ->
    List.iter [ false; true ] ~f:(fun phased ->
      let tax = Bool.to_int taxed in
      List.iter
        [ 3 + tax; tax; 0 ]
        ~f:(fun available ->
          let expect =
            List.filter_map [ true; false ] ~f:(fun free ->
              let cost = tax + if free then 0 else 3 in
              Option.some_if ((not (free && phased)) && cost <= available) (free, cost))
          in
          let scenarios =
            if List.is_empty expect then [ None ] else List.map expect ~f:Option.some
          in
          List.iter scenarios ~f:(fun pick ->
            let t = engine ~active:Seat_2 () in
            let commander = List.hd_exn (I.command_zone t Seat_2) in
            I.add_mana t Seat_2 (Color U) 2;
            I.add_mana t Seat_2 (Color R) 1;
            cast t Seat_2 commander;
            settle t;
            commander.phased_out <- phased;
            if taxed
            then ignore (battlefield t Seat_0 Face_timing_test.arbiter : Cr_object.t);
            let spell = hand t "Sol Ring" in
            let guard =
              I.put_in_hand t ~owner:Seat_2 (from_catalog "Fierce Guardianship")
            in
            I.add_mana t Seat_0 Colorless 1;
            I.add_mana t Seat_2 (Color U) available;
            I.set_phase t ~active:Seat_0 Precombat_main;
            cast t Seat_0 spell;
            Storm_test.go t Seat_2;
            let choices =
              List.filter_mapi (priority t Seat_2) ~f:(fun i -> function
                | Cast_spell
                    { card_id
                    ; card_name
                    ; effective_mana_value
                    ; target = Some (Stack_item _)
                    ; _
                    }
                  when Ids.Card_instance_id.equal card_id guard.id ->
                  Some
                    ( ( String.is_substring card_name ~substring:"[Free]"
                      , effective_mana_value )
                    , i )
                | _ -> None)
            in
            [%test_eq: (bool * int) list] expect (List.map choices ~f:fst);
            Option.iter pick ~f:(fun ((free, cost) as key) ->
              let index = List.Assoc.find_exn choices key ~equal:[%equal: bool * int] in
              act t Seat_2 (Choose_legal_index { index; mana_constraint = None });
              [%test_eq: int] cost guard.mana_spent_total;
              [%test_eq: bool]
                free
                (String.is_substring
                   (stack_line t Seat_1)
                   ~substring:"Without paying its mana cost");
              settle t;
              [%test_eq: Zone.t] Graveyard spell.zone)))))
;;

let%test_unit "CR 113.7a. The public ability face survives a return to hand" =
  let t = engine () in
  let obj = hand t Face_timing_test.birgi in
  let answer = I.put_in_hand t ~owner:Seat_1 (from_catalog "Boomerang") in
  ignore (hand t "Grizzly Bears" : Cr_object.t);
  I.add_mana t Seat_0 (Color R) 5;
  I.add_mana t Seat_1 (Color U) 2;
  A.activate t obj "Harnfel";
  settle t;
  A.activate t obj "Discard a card";
  A.choose t [ "Grizzly Bears" ];
  Storm_test.go t Seat_1;
  cast t Seat_1 answer ~target:(Permanent obj.id);
  ignore (until t (fun () -> Zone.equal obj.zone Hand) : Seat.t * Action.Prompt_kind.t);
  [%test_eq: string] Face_timing_test.birgi (Cr_object.name obj);
  let _, face = List.hd_exn (I.stack_entries_with_faces t) in
  [%test_eq: string] Face_timing_test.harnfel (Option.value_exn face).name;
  settle t
;;

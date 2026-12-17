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
    [ "can't block"
    ; Ids.Card_instance_id.to_string a.id
    ; Ids.Card_instance_id.to_string b.id
    ];
  settle t;
  assert (a.cant_block_this_turn && b.cant_block_this_turn)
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
  [%test_eq: string] Face_timing_test.birgi obj.oracle.name;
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

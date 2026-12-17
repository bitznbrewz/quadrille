open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test

(* Drown in the Loch — 0f264e5b-264e-4e97-9a8d-8ae1d6a286ce Exsanguinate —
   8164b1e8-3350-465e-8a17-75f57d326344 Psychic Frog —
   e157ad1e-be35-47f3-92db-01799f8fb6a5 *)
let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)

let setup ?extra_defs count =
  let t = engine ?extra_defs () in
  let cards =
    [ "Grizzly Bears"
    ; "Opt"
    ; "Ponder"
    ; "Basilisk Collar"
    ; "Arcane Signet"
    ; "Lightning Bolt"
    ; "Island"
    ]
  in
  List.iter (List.take cards count) ~f:(fun name ->
    ignore (I.put_in_graveyard t ~owner:Seat_0 (from_catalog name) : Cr_object.t));
  let drown = I.put_in_hand t ~owner:Seat_1 (from_catalog "Drown in the Loch") in
  I.add_mana t Seat_1 (Color U) 2;
  I.add_mana t Seat_1 (Color B) 1;
  t, drown
;;

(* Drown can still be cast in its creature mode even when the spell's mana value is too
   high. *)
let counter_mode t drown =
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  pass t Seat_0;
  if Option.is_none (cast_index (priority t Seat_1) drown)
  then None
  else (
    cast t Seat_1 drown;
    match decision t with
    | Seat_1, Choose_options { options; min_choices = 1; max_choices = 1; _ } ->
      List.find_mapi options ~f:(fun i label ->
        Option.some_if (String.is_prefix label ~prefix:"Counter") i)
    | _ -> failwith "Expected Drown in the Loch modes")
;;

let boundary ?extra_defs value play =
  List.iter
    [ value - 1; value ]
    ~f:(fun count ->
      let t, drown = setup ?extra_defs count in
      play t;
      [%test_eq: bool] (count >= value) (Option.is_some (counter_mode t drown)))
;;

let exsanguinate t x =
  let spell = hand t "Exsanguinate" in
  I.add_mana t Seat_0 (Color B) 4;
  cast t Seat_0 spell;
  A.choose t [ sprintf "X = %d" x ]
;;

let%test_unit "CR 202.3e. Exsanguinate on the stack counts the chosen X" =
  List.iter [ 0; 1; 2 ] ~f:(fun x -> boundary (x + 2) (fun t -> exsanguinate t x))
;;

let%test_unit "CR 608.2b. Drown checks the same value against the new graveyard size" =
  List.iter [ 4; 5; 6; 7 ] ~f:(fun count ->
    let t, drown = setup count in
    let frog = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Psychic Frog") in
    exsanguinate t 2;
    let i = Option.value_exn (counter_mode t drown) in
    act t Seat_1 (Choose_option_indices [ i ]);
    List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat ->
      ignore (priority t seat : Action.Legal_choice.t list);
      pass t seat);
    A.activate t frog "Exile 3";
    A.choose t [ "Opt"; "Ponder"; "Basilisk Collar" ];
    [%test_eq: int] (count - 3) (List.length (I.graveyard t Seat_0));
    settle t;
    [%test_eq: int] (if count - 3 < 4 then 38 else 40) (I.life t Seat_1))
;;

let%test_unit "CR 601.2f. A tax or discount changes payment while Revelation retains its \
               printed cost"
  =
  List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun owner ->
    boundary 5 (fun t ->
      ignore
        (I.put_on_battlefield t ~owner (from_catalog "Grand Arbiter Augustin IV")
         : Cr_object.t);
      let spell = hand t "Sphinx's Revelation" in
      I.add_mana t Seat_0 (Color W) 1;
      I.add_mana t Seat_0 (Color U) 2;
      if Seat.equal owner Seat_1 then I.add_mana t Seat_0 Colorless 3;
      cast t Seat_0 spell;
      A.choose t [ "X = 2" ];
      [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0))))
;;

let%test_unit "CR 118.8d. X paid in life does not contribute to Toxic Deluge's mana value"
  =
  boundary 3 (fun t ->
    I.add_mana t Seat_0 (Color B) 3;
    cast t Seat_0 (hand t "Toxic Deluge");
    A.choose t [ "Pay 4 life" ];
    [%test_eq: int] 36 (I.life t Seat_0))
;;

let%test_unit "CR 202.3d, 709.3b. Only the chosen half of Revival // Revenge counts" =
  boundary 2 (fun t ->
    let target = List.last_exn (I.graveyard t Seat_0) in
    I.add_mana t Seat_0 (Color W) 2;
    cast
      t
      Seat_0
      ~target:(Permanent target.id)
      (I.put_in_hand t ~owner:Seat_0 (card "Revival")));
  boundary 6 (fun t ->
    I.add_mana t Seat_0 (Color W) 5;
    I.add_mana t Seat_0 (Color B) 1;
    cast t Seat_0 ~target:(Player Seat_2) (I.put_in_hand t ~owner:Seat_0 (card "Revival")))
;;

let%test_unit "CR 118.9c. Overload and warp use the front, a modal back uses its own cost"
  =
  List.iter
    [ "Cyclonic Rift", "Overload", Card.Color.U, 7, 2
    ; "Haliya, Guided by Light", "Warp", W, 1, 3
    ; "Birgi, God of Storytelling", "Harnfel", R, 5, 5
    ]
    ~f:(fun (name, label, color, paid, value) ->
      boundary value (fun t ->
        I.add_mana t Seat_0 (Color color) paid;
        A.activate t (hand t name) label))
;;

let%test_unit "CR 708.2. A face-down spell has no printed cost" =
  let t, drown = setup 0 in
  I.add_mana t Seat_0 Colorless 3;
  A.activate t (hand t "Coveted Falcon") "Disguise";
  assert (Option.is_some (counter_mode t drown))
;;

let%test_unit "CR 107.3b. Citadel casts the top spell for life with X = 0" =
  boundary 2 (fun t ->
    ignore
      (I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Bolas's Citadel")
       : Cr_object.t);
    let spell = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog "Exsanguinate") in
    cast t Seat_0 spell;
    [%test_eq: int] 38 (I.life t Seat_0))
;;

let%test_unit "CR 112.1. Folio's XX activation is not a spell" =
  let t, drown = setup 4 in
  let folio = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Folio of Fancies") in
  let before = List.length (I.hand t Seat_0) in
  I.add_mana t Seat_0 Colorless 4;
  A.activate t folio "Each player draws X";
  A.choose t [ "X = 2" ];
  assert folio.tapped;
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
  assert (Option.is_none (counter_mode t drown));
  settle t;
  [%test_eq: int] (before + 2) (List.length (I.hand t Seat_0))
;;

let%test_unit "CR 202.3e, 707.10. A copied spell retains both X symbols and the chosen X" =
  (* Folio and Vault have XX in activation costs. Model a spell with XXU and storm. *)
  let original =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "Double X probe"
  in
  let def =
    { (Cr_card_dsl.lookup original) with
      extra_keywords = [ Storm ]
    ; mana_cost_override = Some (Cr_mana_cost.make ~x_count:2 [ U ])
    }
  in
  let extra_defs = String.Map.singleton original.name def in
  List.iter [ 4; 5 ] ~f:(fun count ->
    let t, drown = setup ~extra_defs count in
    let probe = I.put_in_hand t ~owner:Seat_0 original in
    I.add_mana t Seat_0 (Color U) 4;
    cast t Seat_0 (hand t "Sol Ring");
    settle t;
    cast t Seat_0 probe;
    A.choose t [ "X = 2" ];
    [%test_eq: string list]
      [ "Double X probe (Storm)"; "Double X probe" ]
      (I.stack_labels t);
    ignore
      (until t (fun () ->
         List.equal
           String.equal
           (I.stack_labels t)
           [ "Double X probe (Storm copy)"; "Double X probe" ])
       : Seat.t * Action.Prompt_kind.t);
    match counter_mode t drown with
    | None -> [%test_eq: int] 4 count
    | Some i ->
      [%test_eq: int] 5 count;
      act t Seat_1 (Choose_option_indices [ i ]);
      (match decision t with
       | Seat_1, Choose_options { options; _ } ->
         [%test_eq: string list]
           [ "Double X probe (Storm copy)"; "Double X probe" ]
           options
       | _ -> failwith "Expected both spell targets"))
;;

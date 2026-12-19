open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Cr_rules_test
open Activation_test
open Deck_card_test
module Dsl = Cr_card_dsl

(* The starting library has no lands. Only the cards added by a scenario should appear in
   its land search, even when several have the same name. *)
let game ?(defs = []) () =
  let deck =
    { Sample_decks.golgari_attrition with
      mainboard =
        List.init 20 ~f:(fun i -> mk_card ~types:[ Sorcery ] (sprintf "Filler %d" i))
    }
  in
  let extra_defs =
    String.Map.of_alist_exn (List.map defs ~f:(fun (d : Dsl.Card_def.t) -> d.name, d))
  in
  let t = make_test_engine ~decks:[ Seat_0, deck; Seat_1, deck ] ~extra_defs () in
  Cr_engine.set_check_invariants t true;
  I.set_phase t ~active:Seat_0 Precombat_main;
  I.set_hold_priority t Seat_0 true;
  t
;;

let cast t ?(generic = 1) ?(colored = [ Card.Color.G ]) name =
  let spell =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Sorcery ] ~generic ~colored name)
  in
  I.add_mana t Seat_0 Colorless generic;
  List.iter colored ~f:(fun color -> I.add_mana t Seat_0 (Color color) 1);
  activate t spell name;
  I.resolve_all_stack t
;;

let land_on_top t name =
  I.put_on_top_of_library t ~owner:Seat_0 (mk_card ~types:[ Land ] name)
;;

let assert_no_land_play t (held : Cr_object.t) =
  assert (Zone.equal held.zone Hand);
  match Cr_engine.advance t with
  | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
    assert (
      not
        (List.exists choices ~f:(function
          | Play_land _ -> true
          | _ -> false)))
  | _ -> failwith "Expected priority after playing a land"
;;

let%test_unit "Explore draws one and allows exactly two land plays in either order, even \
               before an extra turn"
  =
  List.iter [ true; false ] ~f:(fun land_first ->
    let t = game () in
    let first = land_in_hand t "Forest" in
    let second = land_on_top t "Island" in
    let third = land_in_hand t "Swamp" in
    let fourth = land_in_hand t "Mountain" in
    if land_first then play_land t first;
    let before = List.length (I.hand t Seat_0) in
    cast t "Explore";
    [%test_eq: int] (List.length (I.hand t Seat_0)) (before + 1);
    assert (Zone.equal second.zone Hand);
    if not land_first then play_land t first;
    play_land t second;
    assert (Zone.equal first.zone Battlefield && Zone.equal second.zone Battlefield);
    assert_no_land_play t third;
    (* Let cleanup and the turn boundary actually run, with the same active seat. *)
    I.grant_extra_turn t Seat_0;
    Card_mechanic_test.advance_to t End_step;
    let options = Cleanup_discard_test.cleanup_options t ~count:2 in
    let fillers = List.filter_mapi options ~f:(fun i label ->
      Option.some_if (String.is_prefix label ~prefix:"Filler") i) in
    action t (Choose_option_indices (List.take fillers 2));
    Card_mechanic_test.advance_to t Precombat_main;
    play_land t third;
    assert (Zone.equal third.zone Battlefield);
    assert_no_land_play t fourth)
;;

let%test_unit "Urban Evolution and Summer Bloom stack with each other and a permanent" =
  let permanent =
    { (Dsl.Card_def.default ~name:"Extra land" ~coverage:Full) with
      statics = [ Additional_land_drops 1 ]
    }
  in
  let t = game ~defs:[ permanent ] () in
  ignore (put t (mk_card ~types:[ Enchantment ] permanent.name) : Cr_object.t);
  let lands = List.init 6 ~f:(fun _ -> land_in_hand t "Forest") in
  let spare = land_in_hand t "Island" in
  let before = List.length (I.hand t Seat_0) in
  cast t ~generic:3 ~colored:[ G; U ] "Urban Evolution";
  [%test_eq: int] (List.length (I.hand t Seat_0)) (before + 3);
  cast t "Summer Bloom";
  List.iter lands ~f:(play_land t);
  assert_no_land_play t spare
;;

let%test_unit "An opponent's temporary grant cannot increase the active player's limit" =
  let label = "Opponent gets a land play" in
  let watcher =
    { (Dsl.Card_def.default ~name:"Land watcher" ~coverage:Full) with
      triggers =
        [ { (Land_etb_test.trigger (Dsl.Trigger_event.enters ~controller:Opponent (Has_type Land)) label) with
            body = (Core (Extra (`Land_plays 1)))
          }
        ]
    }
  in
  let t = game ~defs:[ watcher ] () in
  ignore
    (I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Enchantment ] watcher.name)
     : Cr_object.t);
  let spare = land_in_hand t "Island" in
  play_land t (land_in_hand t "Forest");
  [%test_eq: string list] (I.stack_labels t) [ label ];
  I.resolve_all_stack t;
  assert_no_land_play t spare
;;

let library_ids t =
  List.map (I.library t Seat_0) ~f:(fun obj -> Ids.Card_instance_id.to_int obj.id)
;;

let assert_shuffled t remaining =
  let after = library_ids t in
  [%test_eq: int list]
    (List.sort after ~compare:Int.compare)
    (List.sort remaining ~compare:Int.compare);
  (* With the fixed engine seed the shuffle changes the remaining order. *)
  assert (not (List.equal Int.equal after remaining))
;;

let%test_unit "Rampant Growth offers each basic, waits for a choice, and shuffles even \
               on failure"
  =
  List.iter [ "Island"; "Fail to find" ] ~f:(fun pick ->
    let t = game () in
    let normal = land_in_hand t "Plains" in
    let mountain = land_on_top t "Mountain" in
    let island = land_on_top t "Island" in
    let forest = land_on_top t "Forest" in
    let dual = land_on_top t "Hallowed Fountain" in
    let before = library_ids t in
    cast t "Rampant Growth";
    (match Cr_engine.advance t with
     | Needs_decision
         { seat = Seat_0
         ; prompt = Choose_options { min_choices = 1; max_choices = 1; options; _ }
         ; _
         } ->
       [%test_eq: string list] options [ "Forest"; "Island"; "Mountain"; "Fail to find" ]
     | _ -> failwith "Expected a basic land search for the controller");
    [%test_eq: int list] (library_ids t) before;
    assert (List.is_empty (I.battlefield t));
    I.check_hidden_info_invariant t;
    choose t [ pick ];
    assert (Option.is_none (I.pending_prompt t));
    List.iter [ forest; mountain; dual ] ~f:(fun obj ->
      assert (Zone.equal obj.zone Library));
    if String.equal pick "Island"
    then (
      assert (
        Zone.equal island.zone Battlefield
        && island.tapped
        && Seat.equal island.controller Seat_0);
      assert_shuffled
        t
        (List.filter before ~f:(( <> ) (Ids.Card_instance_id.to_int island.id))))
    else (
      assert (List.is_empty (I.battlefield t));
      assert_shuffled t before);
    play_land t normal;
    assert (Zone.equal normal.zone Battlefield))
;;

let search_game ?(count = 2) ?(to_top = false) to_zone =
  let def =
    { (Dsl.Card_def.default ~name:"Tutor" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Search_library
                { who = Controller
                ; filter = And [ Has_type Land; Basic ]
                ; to_zone
                ; to_top
                ; tapped = false
                ; count
                ; reveal = true
                ; optional = false; shuffle = true; by_controller = false
                }))
    }
  in
  game ~defs:[ def ] ()
;;

let%test_unit "Multi-card searches allow zero picks and distinct copies, and reject \
               duplicate or excess indices"
  =
  List.iter
    [ []; [ 2 ]; [ 2; 0 ] ]
    ~f:(fun picks ->
      let t = search_game Hand in
      let last = land_on_top t "Forest" in
      let middle = land_on_top t "Island" in
      let first = land_on_top t "Forest" in
      let before = library_ids t in
      cast t "Tutor";
      (match I.pending_prompt t with
       | Some (Seat_0, Choose_options { min_choices = 0; max_choices = 2; options; _ }) ->
         [%test_eq: int] (List.length options) 3
       | _ -> failwith "Expected up to two cards");
      List.iter
        [ [ 0; 0 ]; [ 0; 1; 2 ] ]
        ~f:(fun invalid ->
          assert (
            Result.is_error
              (Cr_engine.apply_action t Seat_0 (Choose_option_indices invalid)));
          [%test_eq: int list] (library_ids t) before);
      action t (Choose_option_indices picks);
      List.iteri [ first; middle; last ] ~f:(fun i obj ->
        let expected = if List.mem picks i ~equal:Int.equal then Zone.Hand else Library in
        [%test_eq: Zone.t] obj.zone expected);
      if List.is_empty picks then assert_shuffled t before)
;;

let%test_unit "A library search shuffles the rest before placing the selected cards in \
               order"
  =
  List.iter [ true; false ] ~f:(fun to_top ->
    let t = search_game ~count:3 ~to_top Library in
    let before = library_ids t in
    let island = land_on_top t "Island" in
    let forest = land_on_top t "Forest" in
    cast t "Tutor";
    (match I.pending_prompt t with
     | Some (Seat_0, Choose_options { min_choices = 0; max_choices = 2; _ }) -> ()
     | _ -> failwith "Expected the search maximum to be capped by available matches");
    action t (Choose_option_indices [ 1; 0 ]);
    let after = library_ids t in
    let #(top, bottom) = List.split_n after (if to_top then 2 else List.length before) in
    let placed, rest = if to_top then top, bottom else bottom, top in
    [%test_eq: int list]
      placed
      (List.map [ island.id; forest.id ] ~f:Ids.Card_instance_id.to_int);
    assert (not (List.equal Int.equal rest before)))
;;

let%test_unit "A search with no matches or zero requested cards still shuffles without \
               prompting"
  =
  List.iter [ 0; 1; 2 ] ~f:(fun count ->
    let t = search_game ~count Battlefield in
    if count = 0 then ignore (land_on_top t "Forest" : Cr_object.t);
    let before = library_ids t in
    cast t "Tutor";
    assert (Option.is_none (I.pending_prompt t) && List.is_empty (I.battlefield t));
    assert_shuffled t before)
;;

let%test_unit "The heuristic controller takes available cards in single and multiple \
               searches"
  =
  let bot = Quadrille_pod.Heuristic_agent.create ~persona:Ramp_value () in
  List.iter [ 1; 2; 3 ] ~f:(fun count ->
    let t = search_game ~count Battlefield in
    let island = land_on_top t "Island" in
    let forest = land_on_top t "Forest" in
    cast t "Tutor";
    match Cr_engine.advance t with
    | Needs_decision { seat = Seat_0; tier; prompt = Choose_options _ as prompt; _ } ->
      let decision, _ =
        Async.Thread_safe.block_on_async_exn (fun () ->
          bot.decide
            ~decision_id:(Ids.Decision_id.of_int count)
            ~tier
            ~view:(Cr_engine.project_for_seat t Seat_0)
            ~prompt
            ~retry_error:None)
      in
      action t decision;
      if count > 1 then Cr_rules_test.order_entries t Seat_0 2;
      assert (Zone.equal forest.zone Battlefield);
      [%test_eq: Zone.t] island.zone (if count = 1 then Library else Battlefield)
    | _ -> failwith "Expected a library search")
;;

open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let deck () =
  Quadrille_core.Decklist.of_file "../../decks/examples/lesbian_mukbang.txt"
  |> Or_error.ok_exn
  |> Deck.of_decklist ~catalog:(force catalog)
  |> Result.ok_or_failwith
;;

let pair ?(main = "98 Wastes") a b =
  Commander_import_test.import (sprintf "Commander:\n1 %s\n1 %s\nDeck:\n%s\n" a b main)
;;

let with_deck deck =
  let decks = Deck.replace_seat (force pod) ~seat:Seat_0 ~deck in
  let t = Cr_rules_test.make_test_engine ~decks ~seed:124 () in
  Cr_engine.set_check_invariants t true;
  I.set_phase t ~active:Seat_0 Precombat_main;
  List.iter (I.seats t) ~f:(fun seat -> I.set_hold_priority t seat true);
  I.check_hidden_info_invariant t;
  t
;;

let%test_unit "CR 702.124 and 903.5. Partners combine identity while remaining two \
               physical cards"
  =
  let deck = deck () in
  [%test_eq: int] 98 (List.length deck.mainboard);
  [%test_eq: Card.Color.t list] [ U; R; G ] (Deck.color_identity deck);
  let restored = Deck.t_of_yojson (Deck.yojson_of_t deck) in
  [%test_eq: Deck.t] deck restored;
  let t = with_deck restored in
  [%test_eq: string list]
    [ "Jenny Flint"; "Madame Vastra" ]
    (List.map (I.command_zone t Seat_0) ~f:Cr_object.physical_name);
  [%test_eq: int] 98 (List.length (I.library t Seat_0) + List.length (I.hand t Seat_0));
  let reject = Commander_import_test.reject in
  pair "Jenny Flint" "Thrasios, Triton Hero" |> reject ~substring:"Multiple commanders";
  pair "Jenny Flint" "Jenny Flint" |> reject ~substring:"Multiple commanders";
  pair "Jenny Flint" "Madame Vastra" ~main:"99 Forest" |> reject ~substring:"100 cards";
  pair "Madame Vastra" "Jenny Flint" ~main:"97 Forest\n1 Plains"
  |> reject ~substring:"color identity";
  pair "Madame Vastra" "Jenny Flint" ~main:"97 Forest\n1 Jenny Flint"
  |> reject ~substring:"copy limit";
  Commander_import_test.import
    "Commander:\n1 Jenny Flint\n1 Madame Vastra\n1 Martha Jones\nDeck:\n97 Forest\n"
  |> reject ~substring:"two"
;;

let%test_unit "CR 702.124. Generic, Character select, Background and Doctor pairs work \
               in both orders"
  =
  List.iter
    [ "Tymna the Weaver", "Thrasios, Triton Hero"
    ; "The Fugitive Doctor", "Martha Jones"
    ; "Karlach, Fury of Avernus", "Raised by Giants"
    ; "Michelangelo, the Heart", "Leonardo, the Balance"
    ]
    ~f:(fun (a, b) ->
      List.iter
        [ a, b; b, a ]
        ~f:(fun (x, y) ->
          let deck = pair x y |> Result.ok_or_failwith in
          [%test_eq: int] 2 (List.length (I.command_zone (with_deck deck) Seat_0))));
  List.iter
    [ "Tymna the Weaver", "Michelangelo, the Heart"
    ; "Martha Jones", "Jenny Flint"
    ; "Tymna the Weaver", "Raised by Giants"
    ; "Tymna the Weaver", "Tymna the Weaver"
    ]
    ~f:(fun (a, b) ->
      pair a b |> Commander_import_test.reject ~substring:"Multiple commanders")
;;

let generic_pair () =
  let deck = pair "Tymna the Weaver" "Thrasios, Triton Hero" |> Result.ok_or_failwith in
  let t = with_deck deck in
  match I.command_zone t Seat_0 with
  | [ a; b ] -> t, a, b
  | _ -> failwith "Missing partner"
;;

let pay t colors =
  List.iter colors ~f:(fun color -> I.add_mana t Seat_0 (Color color) 1);
  I.set_phase t ~active:Seat_0 Precombat_main
;;

let%test_unit "CR 903.8. Recasting one partner does not tax the other" =
  let t, a, b = generic_pair () in
  pay t [ W; B; B ];
  cast t Seat_0 a;
  settle t;
  let kill = I.put_in_hand t ~owner:Seat_0 (from_catalog "Infernal Grasp") in
  pay t [ B; B ];
  cast t Seat_0 kill ~target:(Permanent a.id);
  Commander_zones_test.owner_choice
    t
    a
    ~before:Graveyard
    ~alternative:"Leave in graveyard";
  I.round_trip_suspension t;
  act t Seat_0 (Choose_option_indices [ 0 ]);
  settle t;
  pay t [ G; U ];
  cast t Seat_0 b;
  settle t;
  pay t [ W; B; B ];
  assert (Option.is_none (cast_index (priority t Seat_0) a));
  pay t [ W; W ];
  cast t Seat_0 a;
  settle t;
  [%test_eq: int * int]
    (2, 1)
    (I.commander_casts_by_id t a.id, I.commander_casts_by_id t b.id);
  let view = Cr_engine.project_for_seat t Seat_1 in
  [%test_eq: (string * int) list]
    [ "Tymna the Weaver", 2; "Thrasios, Triton Hero", 1 ]
    (List.hd_exn view.players).commander_casts
;;

let%test_unit "CR 903.10a. 11 and 10 damage are safe until a single partner reaches 21" =
  let t, a, b = generic_pair () in
  pay t [ W; B; B ];
  cast t Seat_0 a;
  settle t;
  pay t [ G; U ];
  cast t Seat_0 b;
  settle t;
  List.iter [ a; b ] ~f:(fun obj -> obj.summoning_sick <- false);
  Cr_object.add_counters a Plus_one 9;
  Cr_object.add_counters b Plus_one 9;
  let attack attackers =
    I.set_phase t ~active:Seat_0 Declare_attackers;
    (match decision t with
     | Seat_0, Declare_attackers _ -> ()
     | _ -> failwith "expected attack");
    act
      t
      Seat_0
      (Declare_attackers
         (List.map attackers ~f:(fun (o : Cr_object.t) ->
            { Action.Attack_assignment.attacker = o.id; defender = Seat_1 })));
    Combat_assignment_test.at_priority t Combat_damage
  in
  attack [ a; b ];
  [%test_eq: int] 19 (I.life t Seat_1);
  assert (I.is_alive t Seat_1);
  let damage id = I.commander_damage_by_id t ~defender:Seat_1 id in
  [%test_eq: int * int] (11, 10) (damage a.id, damage b.id);
  let view = Cr_engine.project_for_seat t Seat_2 in
  [%test_eq: (Seat.t * string * int) list]
    [ Seat_0, "Tymna the Weaver", 11; Seat_0, "Thrasios, Triton Hero", 10 ]
    (List.filter (List.nth_exn view.players 1).commander_damage_taken ~f:(fun (_, _, d) ->
       d > 0));
  a.tapped <- false;
  attack [ a ];
  [%test_eq: int] 22 (damage a.id);
  assert (not (I.is_alive t Seat_1))
;;

let%test_unit "Partner with targets a player who can decline or find only the named card" =
  List.iter [ false; true ] ~f:(fun accept ->
    let t = with_deck (deck ()) in
    let jenny = List.hd_exn (I.command_zone t Seat_0) in
    let vastra = I.put_on_top_of_library t ~owner:Seat_2 (from_catalog "Madame Vastra") in
    pay t [ U; R; R ];
    cast t Seat_0 jenny;
    let choose seat test indices =
      match until t (fun () -> false) with
      | actual, Choose_options { options; _ } ->
        [%test_eq: Seat.t] seat actual;
        test options;
        I.round_trip_suspension t;
        act t seat (Choose_option_indices indices)
      | _, prompt ->
        raise_s [%message "Missing partner prompt" (prompt : Action.Prompt_kind.t)]
    in
    choose Seat_0 (fun options -> [%test_eq: int] 4 (List.length options)) [ 2 ];
    choose
      Seat_2
      (fun options -> [%test_eq: string list] [ "Search"; "Decline" ] options)
      [ (if accept then 0 else 1) ];
    if accept
    then choose Seat_2 (fun options -> [%test_eq: int] 1 (List.length options)) [ 0 ];
    settle t;
    [%test_eq: Zone.t] (if accept then Hand else Library) vastra.zone;
    if not accept
    then
      [%test_eq: Ids.Card_instance_id.t] vastra.id (List.hd_exn (I.library t Seat_2)).id)
;;

let%test_unit "The Jenny and Vastra example has exactly 100 Full cards and 92 distinct \
               built-ins"
  =
  let deck = deck () in
  let report = Cr_card_dsl.Coverage_report.compute [ Seat_0, deck ] in
  [%test_eq: string list] [] report.fallback_names;
  [%test_eq: (string * string) list] [] report.partial_entries;
  [%test_eq: int * int * int * int]
    (100, 100, 0, 0)
    (report.total_cards, report.full_cards, report.partial_cards, report.fallback_cards);
  [%test_eq: int * int * int * int]
    (92, 92, 0, 0)
    ( report.unique_cards
    , report.unique_full
    , report.unique_partial
    , report.unique_fallback );
  [%test_eq: string list] [] (Deck_support.unsupported_names deck);
  List.iter (Deck.cards deck) ~f:(fun oracle ->
    let def = Cr_card_dsl.lookup oracle in
    match I.Validator.validate_bindings ~oracle def with
    | Ok () -> ()
    | Error errors ->
      raise_s
        [%message "Invalid partner deck card" (oracle.name : string) (errors : string list)]);
  let t = with_deck deck in
  List.iter2_exn
    (I.command_zone t Seat_0)
    [ [ Card.Color.U; R; R ]; [ G; G; U; U ] ]
    ~f:(fun obj cost ->
      pay t cost;
      cast t Seat_0 obj;
      ignore (until t (Fn.const false) : Seat.t * Action.Prompt_kind.t);
      act t Seat_0 (Choose_option_indices [ 0 ]);
      ignore (until t (Fn.const false) : Seat.t * Action.Prompt_kind.t);
      act t Seat_0 (Choose_option_indices [ 1 ]);
      settle t;
      [%test_eq: Zone.t] Battlefield obj.zone;
      [%test_eq: int] 1 (I.commander_casts_by_id t obj.id));
  assert (List.is_empty (I.command_zone t Seat_0))
;;

let%test_unit "A printed Partner line cannot grant commander eligibility to an ordinary \
               legendary artifact"
  =
  let deck = pair "Tymna the Weaver" "Thrasios, Triton Hero" |> Result.ok_or_failwith in
  let invalid =
    { deck.commander with
      name = "Unqualified relic"
    ; oracle_text = "Partner"
    ; types = [ Artifact ]
    ; power = None
    ; toughness = None
    }
  in
  assert (
    Result.is_error (Deck.validate_commander_legality { deck with commander = invalid }));
  let walkers = pair "Will Kenrith" "Rowan Kenrith" |> Result.ok_or_failwith in
  [%test_eq: int] 2 (List.length (I.command_zone (with_deck walkers) Seat_0))
;;

let%test_unit "Both pod readers preserve front-face subtypes and the companion in either \
               slot"
  =
  let module Pod = Quadrille_core.Decklist.Pod in
  let card name types subtypes rules =
    `Assoc
      [ "name", `String name
      ; "mana_cost", `Assoc [ "generic", `Int 0; "colored", `List [] ]
      ; "types", `List [ `String types ]
      ; "subtypes", `List (List.map subtypes ~f:(fun s -> `String s))
      ; "is_legendary", `Bool (String.equal types "Creature")
      ; "color_identity", `List []
      ; "oracle_text", `String rules
      ; "keywords", `List []
      ; "effect_spec", `String "External"
      ]
  in
  let doctor = card "Test Doctor" "Creature" [ "Time"; "Lord"; "Doctor" ] "" in
  let companion = card "Test Companion" "Creature" [ "Human" ] "Doctor's companion" in
  let board = List.init 98 ~f:(fun _ -> card "Wastes" "Land" [] "") in
  List.iter
    [ doctor, companion; companion, doctor ]
    ~f:(fun (first, second) ->
      let json =
        `List
          [ `List
              [ `String "Seat_0"
              ; `Assoc
                  [ "name", `String "Travellers"
                  ; "primer", `String ""
                  ; "commander", first
                  ; "partner", second
                  ; "mainboard", `List board
                  ]
              ]
          ]
      in
      let parsed = Pod.of_json json |> Or_error.ok_exn in
      let seat = Pod.find_by_commander parsed "Test Companion" |> Option.value_exn in
      let deck = Deck.of_decklist seat.deck |> Result.ok_or_failwith in
      let file = Stdlib.Filename.temp_file "partner_pod" ".json" in
      Exn.protect
        ~finally:(fun () -> Stdlib.Sys.remove file)
        ~f:(fun () ->
          Yojson.Safe.to_file file json;
          let direct =
            Deck.load_pod_json file |> Result.ok_or_failwith |> List.hd_exn |> snd
          in
          [%test_eq: string] (Deck.commander_name direct) (Deck.commander_name deck);
          List.iter [ deck; direct ] ~f:(fun deck ->
            [%test_eq: int] 2 (List.length (I.command_zone (with_deck deck) Seat_0)))))
;;

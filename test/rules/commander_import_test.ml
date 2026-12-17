open! Core
open Quadrille_protocol
open Quadrille_rules
open Audit_scenario
module Decklist = Quadrille_core.Decklist
module Metadata = Quadrille_core.Card_metadata

let import text =
  Decklist.of_string text |> Or_error.ok_exn |> Deck.of_decklist ~catalog:(force catalog)
;;

let check_command_zone (deck : Deck.t) =
  let decks = Deck.replace_seat (force pod) ~seat:Seat.Seat_0 ~deck in
  let t = Cr_rules_test.make_test_engine ~decks ~seed:903 () in
  Cr_engine.set_check_invariants t true;
  [%test_eq: int] 1 (List.length (I.command_zone t Seat_0));
  let commander = List.hd_exn (I.command_zone t Seat_0) in
  [%test_eq: Card.Oracle_card.t] deck.commander commander.oracle;
  I.check_hidden_info_invariant t
;;

let reject ~substring = function
  | Ok (deck : Deck.t) -> failwithf "Accepted deck led by %s" deck.commander.name ()
  | Error message ->
    if not (String.is_substring message ~substring)
    then raise_s [%message "Unexpected rejection" (substring : string) (message : string)]
;;

let led_by ?(mainboard = "99 Wastes") name =
  import (sprintf "Commander: %s\nDeck:\n%s\n" name mainboard)
;;

let%test_unit "CR 903.3 does not turn Sol Ring into a legendary creature" =
  match import "Commander: Sol Ring\nDeck:\n99 Wastes\n" with
  | Error message -> assert (String.is_substring message ~substring:"Sol Ring")
  | Ok deck ->
    check_command_zone deck;
    let commander = deck.commander in
    raise_s
      [%message "Ineligible commander entered the game" (commander : Card.Oracle_card.t)]
;;

let%test_unit "CR 903.3 rejects unknown and ineligible cards before game creation" =
  List.iter
    [ "Unrecognized Commander"
    ; "Grizzly Bears"
    ; "The Great Henge"
    ; "Smuggler's Copter"
    ; "The Eternity Elevator"
    ; "Deep Space 9"
    ; "The Aetherspark"
    ]
    ~f:(fun name -> led_by name |> reject ~substring:name);
  led_by "Sol Ring # {1} | Legendary Creature" |> reject ~substring:"Sol Ring"
;;

let%test_unit "CR 903.3 and 903.3a preserve eligible cards through serialization and \
               setup"
  =
  List.iter
    [ "Prosper, Tome-Bound"
    ; "Weatherlight"
    ; "Dawnsire, Sunstar Dreadnought"
    ; "Daretti, Scrap Savant"
    ; "Grist, the Hunger Tide"
    ; "Ashaya's Enduring Bond"
    ]
    ~f:(fun name ->
      let deck = led_by name |> Result.ok_or_failwith in
      [%test_eq: Card.Oracle_card.t] (from_catalog name) deck.commander;
      let restored = Deck.t_of_yojson (Deck.yojson_of_t deck) in
      [%test_eq: Deck.t] deck restored;
      check_command_zone restored);
  let vehicle =
    Metadata.make
      ~name:"Vehicle"
      ~supertypes:[ Legendary ]
      ~card_types:[ Artifact ]
      ~subtypes:[ "Vehicle" ]
      ()
  in
  assert (Metadata.can_be_commander vehicle);
  assert (not (Metadata.can_be_commander { vehicle with subtypes = [ "Spacecraft" ] }))
;;

let%test_unit "Only front-face permission is effective and takes priority over catalog \
               exceptions"
  =
  let test name text =
    let metadata =
      Metadata.make
        ~name
        ~supertypes:[ Legendary ]
        ~card_types:[ Planeswalker ]
        ~oracle_text:text
        ()
    in
    let dl =
      Decklist.of_string "Commander: Example\nDeck:\n99 Wastes\n" |> Or_error.ok_exn
    in
    let primary = Decklist.Entry.make ~name ~is_commander:true ~metadata () in
    Deck.of_decklist ~catalog:(force catalog) { dl with commanders = [ primary ] }
  in
  test "Explorer" "Explorer can be your commander."
  |> Result.ok_or_failwith
  |> check_command_zone;
  test
    "Grist, the Hunger Tide"
    "As long as Grist isn't on the battlefield, it's a 1/1 Insect creature in addition \
     to its other types."
  |> Result.ok_or_failwith
  |> check_command_zone;
  List.iter
    [ "(Explorer can be your commander.)"
    ; "Other can be your commander."
    ; "No abilities.\n//\nExplorer can be your commander."
    ]
    ~f:(fun text -> test "Explorer" text |> reject ~substring:"Explorer");
  test "Daretti, Scrap Savant" "No abilities." |> reject ~substring:"Daretti"
;;

let%test_unit "CR 903.4 and 903.5d check mana symbols, reminder text and land subtypes" =
  let test metadata =
    let dl =
      Decklist.of_string "Commander: Prosper, Tome-Bound\nDeck:\n98 Swamp\n"
      |> Or_error.ok_exn
    in
    let entry = Decklist.Entry.make ~name:metadata.Metadata.name ~metadata () in
    Deck.of_decklist
      ~catalog:(force catalog)
      { dl with mainboard = entry :: dl.mainboard }
  in
  let make text =
    Metadata.make
      ~name:"Color check"
      ~card_types:[ Enchantment ]
      ~oracle_text:text
      ~color_identity:(Quadrille_core.Color_identity.of_list [])
      ()
  in
  test (make "Extort (Reminder {W/B}.)") |> Result.ok_or_failwith |> check_command_zone;
  test (make "{W/B}: Draw a card.") |> reject ~substring:"color identity (W)";
  test (Metadata.make ~name:"Typed Land" ~card_types:[ Land ] ~subtypes:[ "Island" ] ())
  |> reject ~substring:"color identity (U)";
  led_by ~mainboard:"98 Wastes\n1 Forest" "Weatherlight"
  |> reject ~substring:"color identity (G)"
;;

let%test_unit "CR 903.5 counts the commander and rejects excess, missing and sideboard \
               cards"
  =
  let prosper ~mainboard = led_by ~mainboard "Prosper, Tome-Bound" in
  prosper ~mainboard:"98 Swamp" |> reject ~substring:"100 cards";
  prosper ~mainboard:"99 Swamp\n1 Sol Ring" |> reject ~substring:"100 cards";
  prosper ~mainboard:"99 Swamp\nSideboard:\n1 Sol Ring" |> reject ~substring:"sideboard";
  prosper ~mainboard:"98 Swamp\n1 Prosper, Tome-Bound" |> reject ~substring:"copy limit";
  prosper ~mainboard:"97 Swamp\n1 Sol Ring\n1 SOL RING" |> reject ~substring:"copy limit";
  prosper ~mainboard:"97 Swamp\n1 Malakir Rebirth // Malakir Mire\n1 Malakir Rebirth"
  |> reject ~substring:"copy limit";
  import "Commander:\n1 Tymna the Weaver\n1 Thrasios, Triton Hero\nDeck:\n98 Forest\n"
  |> reject ~substring:"Multiple commanders";
  import "Commander:\n2 Prosper, Tome-Bound\nDeck:\n98 Swamp\n"
  |> reject ~substring:"exactly one"
;;

let%test_unit "CR 702.139d keeps a companion outside the 100 cards and reports \
               unsupported play"
  =
  List.iter
    [ "Companion:\n1 Lurrus of the Dream-Den"; "Companion: Lurrus of the Dream-Den" ]
    ~f:(fun companion ->
      let text =
        "Commander: Karlov of the Ghost Council\nDeck:\n99 Plains\n" ^ companion
      in
      let dl = Decklist.of_string text |> Or_error.ok_exn in
      [%test_eq: int] 100 (Decklist.total_cards dl);
      [%test_eq: string] "Lurrus of the Dream-Den" (List.hd_exn dl.sideboard).name;
      Deck.of_decklist ~catalog:(force catalog) dl
      |> reject ~substring:"outside-game companion")
;;

let%test_unit "CR 903.5b honors basic land and finite and unlimited printed copy limits" =
  let prosper mainboard = led_by ~mainboard "Prosper, Tome-Bound" in
  prosper
    "9 Nazgûl\n7 Seven Dwarves\n30 Rat Colony\n3 Dragon's Approach\n50 Snow-Covered Swamp"
  |> Result.ok_or_failwith
  |> check_command_zone;
  prosper "10 Nazgûl\n89 Swamp" |> reject ~substring:"Nazgûl (9)";
  prosper "8 Seven Dwarves\n91 Swamp" |> reject ~substring:"Seven Dwarves (7)"
;;

let%test_unit "Aesi and Prosper presets still populate a single command zone" =
  List.iter [ "aesi_simic_ramp"; "prosper_rakdos_treasure" ] ~f:(fun file ->
    Decklist.of_file ("../../decks/" ^ file ^ ".txt")
    |> Or_error.ok_exn
    |> Deck.of_decklist ~catalog:(force catalog)
    |> Result.ok_or_failwith
    |> check_command_zone)
;;

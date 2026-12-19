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
  [%test_eq: Card.Oracle_card.t] deck.commander (Cr_types.Cr_object.For_view.oracle commander);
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
  import "Commander:\n1 Tymna the Weaver\n1 Prosper, Tome-Bound\nDeck:\n98 Forest\n"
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

let%test_unit "CR 903.4b requires a pregame choice only when designated as commander" =
  List.iter [ "The Prismatic Piper"; "Faceless One"; "Clara Oswald" ] ~f:(fun name ->
    led_by name |> reject ~substring:"pregame color choice");
  led_by
    "Weatherlight"
    ~mainboard:"96 Wastes\n1 The Prismatic Piper\n1 Faceless One\n1 Clara Oswald"
  |> Result.ok_or_failwith
  |> check_command_zone;
  led_by "Tymna the Weaver" |> Result.ok_or_failwith |> check_command_zone
;;

let%test_unit "CR 903.5b internal whitespace cannot disguise a second copy" =
  led_by "Weatherlight" ~mainboard:"97 Wastes\n1 Sol Ring\n1 Sol  Ring"
  |> reject ~substring:"copy limit";
  led_by "Weatherlight" ~mainboard:"98 Wastes\n1 Unrecognized Placeholder"
  |> Result.ok_or_failwith
  |> check_command_zone;
  led_by "Weatherlight" ~mainboard:"98 Wastes\n1 Lightning  Bolt"
  |> reject ~substring:"color identity"
;;

let%test_unit "CR 903.5 direct pod imports validate expanded decks before game creation" =
  let open Yojson.Safe.Util in
  let pods = Yojson.Safe.from_file "../../data/playgroup_pod.json" |> to_list in
  let first = List.hd_exn pods |> to_list in
  let seat, deck = List.hd_exn first, List.last_exn first in
  let commander = member "commander" deck in
  let board = member "mainboard" deck |> to_list in
  let load ?(extra = []) ?(allow_wishboard = false) mainboard =
    let fields = List.Assoc.remove (to_assoc deck) "mainboard" ~equal:String.equal in
    let entry =
      `List [ seat; `Assoc ((("mainboard", `List mainboard) :: fields) @ extra) ]
    in
    let path = Stdlib.Filename.temp_file "quadrille_pod_" ".json" in
    Exn.protect
      ~finally:(fun () -> Stdlib.Sys.remove path)
      ~f:(fun () ->
        Yojson.Safe.to_file path (`List (entry :: List.tl_exn pods));
        Deck.load_pod_json ~allow_wishboard path
        |> Result.map ~f:(fun decks -> snd (List.hd_exn decks)))
  in
  load board |> Result.ok_or_failwith |> check_command_zone;
  load (List.tl_exn board) |> reject ~substring:"100 cards";
  load (commander :: board) |> reject ~substring:"100 cards";
  load (commander :: List.tl_exn board) |> reject ~substring:"copy limit";
  load ~extra:[ "commander", commander ] board
  |> reject ~substring:"exactly one commander";
  load ~extra:[ "partner", commander ] board |> reject ~substring:"Multiple commanders";
  load ~extra:[ "sideboard", `List [ commander ] ] board |> reject ~substring:"sideboard";
  let auxiliary name typ =
    `Assoc
      [ "name", `String name
      ; "types", `List [ `String typ ]
      ; "is_legendary", `Bool false
      ; "oracle_text", `String ""
      ; "mana_cost", `Assoc [ "generic", `Int 0; "colored", `List [] ]
      ; "color_identity", `List []
      ; "keywords", `List []
      ; "effect_spec", member "effect_spec" (List.hd_exn board)
      ]
  in
  let attractions =
    List.map
      [ "Balloon Stand"
      ; "Bounce Chamber"
      ; "Bumper Cars"
      ; "Clown Extruder"
      ; "Concession Stand"
      ; "Costume Shop"
      ; "Drop Tower"
      ; "Ferris Wheel"
      ; "Foam Weapons Kiosk"
      ; "Fortune Teller"
      ]
      ~f:(fun name -> auxiliary name "Artifact")
  in
  let wishes = `List [ auxiliary "Boltwave" "Sorcery" ] in
  List.iter [ "wishboard"; "sideboard" ] ~f:(fun section ->
    let extra = [ "attractions", `List attractions; section, wishes ] in
    load ~extra board |> reject ~substring:"sideboard";
    load ~allow_wishboard:true ~extra:((section, wishes) :: extra) board
    |> reject ~substring:"Duplicate";
    let d = load ~allow_wishboard:true ~extra board |> Result.ok_or_failwith in
    [%test_eq: int * int * int]
      (99, 10, 1)
      (List.length d.mainboard, List.length d.attractions, List.length d.wishboard);
    [%test_eq: string] "Boltwave" (List.hd_exn d.wishboard).name;
    check_command_zone d;
    let entry = `List [ seat; `Assoc (extra @ to_assoc deck) ] in
    let parsed =
      Decklist.Pod.of_json (`List [ entry ]) |> Or_error.ok_exn |> List.hd_exn
    in
    [%test_eq: int * int]
      (10, 1)
      (List.length parsed.deck.attractions, List.length parsed.deck.sideboard));
  load ~allow_wishboard:true ~extra:[ "maybeboard", wishes ] board
  |> reject ~substring:"sideboard";
  let card = `Assoc (("quantity", `Int 2) :: to_assoc (List.hd_exn board)) in
  load (card :: List.tl_exn board) |> reject ~substring:"quantity";
  List.iter
    [ "layout", `String "double_faced_token"; "is_token", `Bool true ]
    ~f:(fun tag ->
      let card = `Assoc (tag :: to_assoc (List.hd_exn board)) in
      load (card :: List.tl_exn board) |> reject ~substring:"token")
;;

let%test_unit "CR 108.2b token layout survives an inline legality override" =
  let dl =
    Decklist.of_string "Commander: Weatherlight\nDeck:\n98 Wastes\n" |> Or_error.ok_exn
  in
  let name = "Treasure" in
  let metadata =
    Metadata.make
      ~name
      ~card_types:[ Artifact ]
      ~layout:(Other "token")
      ~commander_legality:Legal
      ()
  in
  let token = Decklist.Entry.make ~name ~metadata () in
  Deck.of_decklist ~catalog:(force catalog) { dl with mainboard = token :: dl.mainboard }
  |> reject ~substring:"token"
;;

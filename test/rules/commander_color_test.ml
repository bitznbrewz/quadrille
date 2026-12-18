open! Core
open Quadrille_protocol
open Quadrille_rules
open Audit_scenario
module Catalog = Quadrille_core.Catalog

let import commander card =
  Quadrille_core.Decklist.of_string
    (sprintf "Commander: %s\nDeck:\n98 Wastes\n1 %s\n" commander card)
  |> Or_error.ok_exn
  |> Deck.of_decklist ~catalog:(force catalog)
;;

let%test_unit "CR 903.4 and 903.5c distinguish color identity from mana production" =
  let allowed commander card =
    let deck = import commander card |> Result.ok_or_failwith in
    let decks = Deck.replace_seat (force pod) ~seat:Seat_0 ~deck in
    let t = Cr_rules_test.make_test_engine ~decks () in
    Cr_engine.set_check_invariants t true;
    I.check_hidden_info_invariant t;
    (Cr_types.Cr_object.For_view.oracle (List.hd_exn (I.command_zone t Seat_0))).color_identity
  in
  [%test_eq: Card.Color.t list] [] (allowed "Weatherlight" "Urborg, Tomb of Yawgmoth");
  [%test_eq: Card.Color.t list] [ R ] (allowed "Rograkh, Son of Rohgahh" "Mountain");
  List.iter
    [ "Weatherlight", "Aether Spellbomb", "U"
    ; "Sheoldred, the Apocalypse", "Sorin of House Markov", "W"
    ; "Azula, Cunning Usurper", "Mountain", "R"
    ]
    ~f:(fun (commander, card, color) ->
      match import commander card with
      | Ok _ -> failwith card
      | Error msg ->
        assert (String.is_substring msg ~substring:("color identity (" ^ color ^ ")")))
;;

let%test_unit "Explicit metadata, custom catalogs and inline specs keep their own colors" =
  let name = "Aether Spellbomb" in
  let entry = Catalog.find (force catalog) name |> Option.value_exn in
  let colors ?metadata e =
    (Deck.oracle_card_of_catalog_entry ?metadata e).color_identity
  in
  [%test_eq: Card.Color.t list] [ U ] (colors entry);
  [%test_eq: Card.Color.t list]
    []
    (colors ~metadata:(Catalog.Entry.to_metadata entry) entry);
  let metadata = Catalog.Entry.to_metadata ~oracle_text:"{G}: Draw a card." entry in
  [%test_eq: Card.Color.t list] [ G ] (colors ~metadata entry);
  [%test_eq: Card.Color.t list]
    [ R ]
    (colors { entry with mana_cost = Quadrille_core.Mana.Cost.of_string_exn "{R}" });
  (* This inline spec is structurally identical to the catalog entry. *)
  assert (Result.is_ok (import "Weatherlight" "Fist of Suns # {3} | Artifact"));
  assert (Result.is_error (import "Weatherlight" "Fist of Suns # note"))
;;

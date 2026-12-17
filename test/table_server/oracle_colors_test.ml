open! Core
open Quadrille_table
open Quadrille_table_server
module Color = Quadrille_protocol.Card.Color

let colors reference = (Rules_deck.card_ref_to_enriched_oracle reference).color_identity

let%test_unit "CR 903.4: a Scryfall color indicator applies to the commander at import" =
  let commander =
    Card_ref.simple
      ~scryfall_id:"a4fab67f-00c2-4125-9262-d21a29411797"
      ~type_line:"Legendary Creature — Kobold Warrior"
      ~mana_cost:"{0}"
      ~oracle_text:
        "First strike, menace, trample\n\
         Partner (You can have two commanders if both have partner.)"
      ~power:"0"
      ~toughness:"1"
      "Rograkh, Son of Rohgahh"
  in
  let mainboard =
    List.init 99 ~f:(fun _ ->
      Card_ref.simple ~type_line:"Basic Land — Mountain" "Mountain")
  in
  let result =
    Rules_deck.of_card_refs ~name:"Rograkh" ~commanders:[ commander ] ~mainboard ()
    |> Result.ok_or_failwith
  in
  [%test_eq: Color.t list] [ R ] result.deck.commander.color_identity;
  [%test_eq: Color.t list] [] (colors { commander with scryfall_id = None })
;;

let%test_unit "CR 903.4d: match the rules text on both faces, including the back color \
               indicator"
  =
  let card =
    Scryfall.card_ref_of_scryfall_json
      (Yojson.Safe.from_string
         {|
    {"name":"Cloistered Youth // Unholy Fiend","id":"f8b8f0b4-71e1-4822-99a1-b1b3c2f10cb2",
     "layout":"transform","card_faces":[
      {"name":"Cloistered Youth","type_line":"Creature — Human","mana_cost":"{1}{W}","power":"1","toughness":"1",
       "oracle_text":"At the beginning of your upkeep, you may transform this creature."},
      {"name":"Unholy Fiend","type_line":"Creature — Horror","mana_cost":"","color_indicator":["B"],"power":"3","toughness":"3",
       "oracle_text":"At the beginning of your end step, you lose 1 life."}]}
  |})
    |> Or_error.ok_exn
  in
  [%test_eq: Color.t list] [ W; B ] (colors card);
  let faces =
    List.mapi card.faces ~f:(fun i face ->
      if i = 0 then face else { face with oracle_text = "{G}: Draw a card." })
  in
  [%test_eq: Color.t list] [ W; G ] (colors { card with faces })
;;

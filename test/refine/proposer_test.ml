open! Core
open Quadrille_core
open Quadrille_refine

let%test_unit "Aesi keeps the exact validated proposals and deltas at each swap limit" =
  let catalog =
    Catalog.load_sexp_file "../../catalogs/edh_staples.sexp" |> Or_error.ok_exn
  in
  let decklist = Decklist.of_file "../../decks/aesi_simic_ramp.txt" |> Or_error.ok_exn in
  let target_bracket = Bracket.Tier.Bracket_3 in
  let stage_0 = Evaluator.run_stage_0 ~catalog ~target_bracket decklist in
  let delta_games = 12 in
  let base_seed = 193 in
  let expected =
    [ "Rhystic Study", "Attunement"
    ; "Worldly Tutor", "Brainsurge"
    ; "Mystical Tutor", "Champion of Wits"
    ; "Sylvan Scrying", "Compulsive Research"
    ; "Crop Rotation", "Day's Undoing"
    ; "Cyclonic Rift", "Aura Flux"
    ]
    |> List.mapi ~f:(fun i (cut, add) ->
      let category, reason =
        if i < 2
        then
          ( "bracket_compliance"
          , sprintf
              "Cut Game Changer %s to meet B3 cap (3 max); replace with same-role non-GC \
               %s"
              cut
              add )
        else
          ( "bracket_tuning"
          , sprintf
              "Dial back velocity toward B3 by swapping high-power staple %s for fair \
               curve piece %s"
              cut
              add )
      in
      Proposer.build_validated_proposal
        ~catalog
        ~target_bracket
        ~locked_cards:[]
        ~decklist
        ~id:(sprintf "p%d" (i + 1))
        ~cut
        ~add
        ~category
        ~reason
        ~source:"programmatic"
        ~delta_games
        ~base_seed
        ()
      |> Result.ok_or_failwith)
  in
  assert (List.for_all expected ~f:(fun p -> Option.is_some p.delta));
  let sexps = List.map ~f:Types.Swap_proposal.sexp_of_t in
  List.iter [ -1; 0; 1; 2; 5; 30 ] ~f:(fun max_swaps ->
    let proposals =
      Proposer.propose_programmatic
        ~catalog
        ~target_bracket
        ~locked_cards:[]
        ~stage_0
        ~max_swaps
        ~delta_games
        ~base_seed
        decklist
    in
    [%test_eq: Sexp.t list]
      (sexps (List.take expected (Int.max 0 max_swaps)))
      (sexps proposals))
;;

let card
  ?(types = [ Card_metadata.Card_type.Artifact ])
  ?(abilities = [])
  ?(cost = "0")
  name
  =
  Catalog.Entry.make
    ~name
    ~card_types:types
    ~abilities
    ~mana_cost:(Mana.Cost.of_string_exn cost)
    ()
;;

let land_card = card ~types:[ Land ]
let rock = card ~abilities:[ Mana_producer { produces = Colorless; amount = 1 } ]
let draw = card ~abilities:[ Card_draw 3 ] ~cost:"2"

let swaps ?(locked_cards = []) ?(max_swaps = 5) ~target_bracket catalog mainboard =
  let deck =
    Decklist.of_string ("Commander:\n1 Test Commander\n\nDeck:\n" ^ mainboard)
    |> Or_error.ok_exn
  in
  Proposer.propose_programmatic
    ~catalog
    ~target_bracket
    ~locked_cards
    ~max_swaps
    ~evaluate_deltas:false
    deck
  |> List.map ~f:(fun p -> p.id, p.cut, p.add, p.category)
;;

let%test_unit "only successful swaps consume capacity, cuts, adds and IDs" =
  (* The best draw spell completes an illegal combo. Do not fall through to the
     second-best draw spell. The same cut can still fix interaction. *)
  let entries =
    [ draw "Exquisite Blood"
    ; draw "Other draw"
    ; card ~abilities:[ Interaction Removal ] ~cost:"1" "Removal"
    ]
  in
  [%test_eq: (string * string * string * string) list]
    [ "p1", "Filler", "Removal", "interaction" ]
    (swaps
       ~locked_cards:[ "Sanguine Bond" ]
       ~target_bracket:Bracket_3
       ~max_swaps:1
       (Catalog.of_entries entries)
       "1 Sanguine Bond\n1 Filler\n97 Wastes\n");
  (* Brain Freeze is invalid while Underworld Breach remains in the deck. It is still
     available for the very next cut, which removes Breach. *)
  [%test_eq: (string * string * string * string) list]
    [ "p1", "Underworld Breach", "Brain Freeze", "bracket_compliance" ]
    (swaps
       ~target_bracket:Bracket_2
       ~max_swaps:1
       (Catalog.of_entries [ draw "Brain Freeze"; draw "Z Draw" ])
       "1 Demonic Tutor\n1 Underworld Breach\n97 Wastes\n")
;;

let%test_unit "rolling Game Changer caps still apply across roles and within one role" =
  [%test_eq: (string * string * string * string) list]
    [ "p1", "A", "Jeska's Will", "ramp"; "p2", "B", "Z Draw", "card_draw" ]
    (swaps
       ~locked_cards:[ "Demonic Tutor"; "Worldly Tutor" ]
       ~target_bracket:Bracket_3
       (Catalog.of_entries
          [ rock ~cost:"1" "Jeska's Will"; draw "Rhystic Study"; draw "Z Draw" ])
       "1 Demonic Tutor\n1 Worldly Tutor\n1 A\n1 B\n95 Wastes\n");
  [%test_eq: (string * string * string * string) list]
    [ "p1", "A", "Ancient Tomb", "mana_base"; "p2", "B", "Z Land", "mana_base" ]
    (swaps
       ~locked_cards:[ "Chrome Mox"; "Mox Opal" ]
       ~target_bracket:Bracket_4
       (Catalog.of_entries
          [ land_card "Ancient Tomb"; land_card "Gemstone Caverns"; land_card "Z Land" ])
       "1 Chrome Mox\n1 Mox Opal\n1 A\n1 B\n34 Wastes\n")
;;

let%test_unit "the same role can require a fair replacement then allow fast mana" =
  [%test_eq: (string * string * string * string) list]
    [ "p1", "Chrome Mox", "Z Rock", "bracket_compliance"
    ; "p2", "Filler", "Dark Ritual", "ramp"
    ]
    (swaps
       ~target_bracket:Bracket_3
       (Catalog.of_entries
          [ rock "Chrome Mox"; rock ~cost:"2" "Dark Ritual"; rock ~cost:"2" "Z Rock" ])
       "1 Chrome Mox\n1 Filler\n97 Wastes\n")
;;

let%test_unit "land ties use case-sensitive names, exclusions use normalized front faces" =
  let entries =
    [ land_card "alpha"
    ; land_card "Zulu // Two"
    ; land_card "Zulu // One"
    ; land_card "Already here // Back"
    ; land_card ~abilities:[ Enters_tapped ] "A tapped land"
    ; land_card ~abilities:[ Mana_producer { produces = Fixed Blue; amount = 1 } ] "Blue"
    ; land_card "Plains"
    ]
  in
  let mainboard = "1 A Locked // Back\n1 Already here\n1 C\n1 B\n33 Wastes\n" in
  let run entries =
    swaps
      ~target_bracket:Bracket_3
      ~locked_cards:[ "a LOCKED"; "Already here" ]
      (Catalog.of_entries entries)
      mainboard
  in
  let expected =
    [ "p1", "B", "Zulu // One", "mana_base"; "p2", "C", "alpha", "mana_base" ]
  in
  [%test_eq: (string * string * string * string) list] expected (run entries);
  [%test_eq: (string * string * string * string) list] expected (run (List.rev entries));
  [%test_eq: (string * string * string * string) list]
    [ "p1", "B", "Wastes", "mana_base" ]
    (run [])
;;

let%test_unit "catalog changes between requests affect the next pick" =
  let catalog = Catalog.of_entries [ rock ~cost:"2" "Slow" ] in
  let run () =
    swaps ~target_bracket:Bracket_3 ~max_swaps:1 catalog "1 Filler\n98 Wastes\n"
  in
  [%test_eq: (string * string * string * string) list]
    [ "p1", "Filler", "Slow", "ramp" ]
    (run ());
  Catalog.add catalog (rock ~cost:"1" "Fast");
  [%test_eq: (string * string * string * string) list]
    [ "p1", "Filler", "Fast", "ramp" ]
    (run ())
;;

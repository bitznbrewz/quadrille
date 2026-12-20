open! Core
open Quadrille_core

let%test_unit "each shipped deck has one or two commanders, 100 cards and only basic \
               repeats"
  =
  let basics =
    String.Set.of_list [ "plains"; "island"; "swamp"; "mountain"; "forest"; "wastes" ]
  in
  let files =
    List.concat_map [ "../../decks"; "../../decks/examples" ] ~f:(fun dir ->
      Stdlib.Sys.readdir dir
      |> Array.to_list
      |> List.filter ~f:(String.is_suffix ~suffix:".txt")
      |> List.sort ~compare:String.compare
      |> List.map ~f:(Filename.concat dir))
  in
  assert (not (List.is_empty files));
  List.iter files ~f:(fun path ->
    let name = Filename.basename path in
    let contents = In_channel.read_all path in
    let deck = Decklist.of_string ~name contents |> Or_error.ok_exn in
    let fail message = failwithf "%s: %s" name message () in
    (match deck.commanders with
     | [ { quantity = 1; _ } ] | [ { quantity = 1; _ }; { quantity = 1; _ } ] -> ()
     | _ -> fail "expected one or two commanders");
    if not (List.is_empty deck.warnings) then fail (String.concat ~sep:", " deck.warnings);
    let expected_auxiliary = if String.equal name "circus_of_value.txt" then 22, 23 else 0, 0 in
    if not (Poly.equal expected_auxiliary (List.length deck.attractions, List.length deck.sideboard))
    then fail "unexpected Attraction deck or sideboard";
    List.iter (deck.attractions @ deck.sideboard) ~f:(fun entry ->
      if entry.quantity <> 1 then fail ("expected singleton " ^ entry.name));
    if Decklist.mainboard_count deck <> 100 - List.length deck.commanders || Decklist.total_cards deck <> 100
    then fail "expected 100 cards including commanders";
    Decklist.expanded_names deck
    |> List.map ~f:String.lowercase
    |> List.filter ~f:(fun card -> not (Set.mem basics card))
    |> List.find_a_dup ~compare:String.compare
    |> Option.iter ~f:(fun card -> fail ("duplicate " ^ card)))
;;

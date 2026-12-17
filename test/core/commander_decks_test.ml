open! Core
open Quadrille_core

let%test_unit "each shipped deck has one commander, 99 mainboard cards and only basic \
               repeats"
  =
  let basics =
    String.Set.of_list [ "plains"; "island"; "swamp"; "mountain"; "forest"; "wastes" ]
  in
  let dir = "../../decks" in
  let files =
    Stdlib.Sys.readdir dir
    |> Array.to_list
    |> List.filter ~f:(String.is_suffix ~suffix:".txt")
    |> List.sort ~compare:String.compare
  in
  assert (not (List.is_empty files));
  List.iter files ~f:(fun name ->
    let contents = In_channel.read_all (Filename.concat dir name) in
    let deck = Decklist.of_string ~name contents |> Or_error.ok_exn in
    let fail message = failwithf "%s: %s" name message () in
    (match deck.commanders with
     | [ { quantity = 1; _ } ] -> ()
     | _ -> fail "expected a single commander");
    if not (List.is_empty deck.warnings) then fail (String.concat ~sep:", " deck.warnings);
    if not (List.is_empty deck.sideboard) then fail "unexpected sideboard";
    if Decklist.mainboard_count deck <> 99 || Decklist.total_cards deck <> 100
    then fail "expected exactly 99 mainboard cards";
    Decklist.expanded_names deck
    |> List.map ~f:String.lowercase
    |> List.filter ~f:(fun card -> not (Set.mem basics card))
    |> List.find_a_dup ~compare:String.compare
    |> Option.iter ~f:(fun card -> fail ("duplicate " ^ card)))
;;

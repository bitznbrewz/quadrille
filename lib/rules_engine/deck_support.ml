open! Core
module Dsl = Cr_card_dsl

(* Validation runs a sandbox game, so it belongs here, outside engine lookup. Refuse stale
   unsanitized overlays too: the engine must play the same definition (including Partial
   omissions) that passed validation. *)
let resolve ~extra_defs oracle =
  match Dsl.resolve ~extra_defs oracle with
  | (Builtin _ | Fallback _) as result -> result
  | Compiled def as result ->
    (match Cr_engine.validate_card_def ~oracle def with
     | Ok (validated, _) when Dsl.Card_def.equal validated def -> result
     | Ok _ | Error _ -> Dsl.resolve oracle)
;;

let wishboard_enabled (deck : Quadrille_core.Decklist.t) =
  not (List.is_empty deck.sideboard)
  && Quadrille_core.Decklist.supports_wishboard deck
  && List.exists (deck.commanders @ deck.mainboard) ~f:(fun entry ->
    Dsl.uses_wishboard entry.name)
;;

let unsupported_names ?(extra_defs = String.Map.empty) (deck : Deck.t) =
  let extra_defs = Dsl.normalize_extra_defs extra_defs in
  Deck.cards deck
  |> List.filter_map ~f:(fun oracle ->
    match resolve ~extra_defs oracle with
    | Builtin _ | Compiled _ -> None
    | Fallback _ -> Some oracle.name)
  |> List.dedup_and_sort ~compare:String.compare
;;

let error_message names =
  sprintf
    "Unsupported rules cards (%d): %s"
    (List.length names)
    (String.concat ~sep:", " names)
;;

open! Core
open Quadrille_protocol

(** Revalidate a selected overlay against the actual deck card. Pass a normalized map. *)
val resolve
  :  extra_defs:Cr_card_dsl.Card_def.t String.Map.t
  -> Card.Oracle_card.t
  -> Cr_card_dsl.Resolution.t

(** The rules lobby and refinement workbench opt into a Rule 0 wishboard
    only when a starting card can search it and every entry is eligible. *)
val wishboard_enabled : Quadrille_core.Decklist.t -> bool

(** Sorted unique names including the commander. Partial omissions remain in
    [Cr_card_dsl.Coverage_report.partial_entries]. *)
val unsupported_names
  :  ?extra_defs:Cr_card_dsl.Card_def.t String.Map.t
  -> Deck.t
  -> string list

val error_message : string list -> string

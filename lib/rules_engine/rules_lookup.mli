open! Core
open Quadrille_protocol

(** Local zero-latency lexical search over MTG Comprehensive Rules (CR)
    sections and Scryfall-style card rulings. *)
type t

(** Embedded index covering core Commander, stack, priority, layers, SBAs,
    replacement effects, combat, and loop rules. *)
val default : unit -> t

(** Parse an official Wizards [MagicCompRules.txt] file and index its numbered
    rules alongside the embedded rulings. *)
val of_comp_rules_text : string -> t

val search : t -> ?limit:int -> string -> Rpc_protocol.Rules_hit.t list

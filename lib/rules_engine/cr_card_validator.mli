(** Deterministic Stage 1 static semantic and honesty linter for runtime-compiled
    [Cr_card_dsl.Card_def.t] definitions. *)

open! Core
open Quadrille_protocol

(** Structural invariants shared by the engine, replay, and the compiler.
    This does not apply the compiler's narrower set of permitted effects. *)
val validate_bindings
  : oracle:Card.Oracle_card.t -> Cr_card_dsl.Card_def.t -> (unit, string list) Result.t

(** Validates a runtime-compiled [Card_def.t] against [oracle]:
    - Sexp round-trip equality
    - Normalized name match (exact or front-face)
    - Sane numeric parameter bounds (rejecting negative sentinels and absurd values)
    - Structural bounds ([Modal], [Sequence] depth <= 8, no zero-cost infinite loops,
      [from_zone = Battlefield] on activated abilities)
    - Rejection of card-specific hardcoded DSL constructors
    - Mechanical honesty downgrade ([Full] -> [Partial]) when the engine fixes a
      meaningful choice such as the order of separate payment groups. *)
val lint_card_def
  :  oracle:Card.Oracle_card.t
  -> Cr_card_dsl.Card_def.t
  -> (Cr_card_dsl.Card_def.t * string list, string list) Result.t

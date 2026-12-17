open! Core
open Quadrille_protocol

(** Sparse color identities for the pinned Oracle snapshot. Each result is paired with a
    digest of the source data, so a custom card sharing its name can keep its supplied
    characteristics.

    Use the bulk file and catalog hashes pinned in docs/catalog-audit/full-audit.md. Check
    both live conversions from the repository root with
    {[
      gzip -dc data/oracle-cards.jsonl.gz |
        opam exec --switch=oxcaml -- dune exec test/table_server/gen_oracle_colors.exe -- \
          --check lib/rules_engine/oracle_colors.ml
    ]}
    Use [--write] to regenerate after either input changes. *)

val catalog : string -> (string * Card.Color.t list) option
val table : string -> (string * Card.Color.t list) option

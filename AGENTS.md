# Quadrille Engineering Guide

Quadrille is an OCaml 5 / Jane Street Core & Async monorepo (`quadrille`) with a React/TypeScript web viewer (`web/`). All verification is local-only (no `.github/workflows/`).

## Toolchain & Fast Iteration Loop

- Always run OCaml commands via the `oxcaml` opam switch:
  `opam exec --switch=oxcaml -- <cmd>`
- Fast package test loop during iteration:
  `opam exec --switch=oxcaml -- dune runtest test/<pkg>`
  (packages: `core`, `goldfish`, `pod`, `refine`, `rules`, `table`, `table_server`).
- Quick cross-stack gate during iteration (invariants, `@check`, wire drift, TS typecheck, Node tests):
  `./scripts/verify.sh --quick`
- Full pre-handoff gate (adds `ocamlformat` on newly added files, full `dune runtest`, and `npm run build`):
  `./scripts/verify.sh --fmt-changed`
- Shared worktrees: if `dune` reports `_build/.lock` is held, wait 2-3s and retry; never delete `_build/`.

## Architecture & Retired Code

- `Cr_engine` (`lib/rules_engine/cr_engine.ml`) is the sole authoritative Commander rules engine.
- Legacy `Core_engine` is permanently deleted. Never reintroduce a `Core_engine` module or reference; `tools/check_repo_invariants.py` rejects any occurrence across `lib/`, `bin/`, `test/`, and `web/src/`.

## `Cr_card_dsl` Honesty & Rules Testing

- Honesty rule: never silently auto-pick a meaningful player choice (targets, modes, discards, scry/surveil, optional payments) in `Cr_card_dsl` without marking the card `~coverage:(Partial "<exact omission>")` so it appears in `Coverage_report.partial_entries`.
- For every new CR rules interaction or card mechanic, add a deterministic `Cr_engine.Inspect` scenario test in `test/rules/` with `Cr_engine.set_check_invariants engine true`.

## Wire, Table Server & RPC Discipline

- After modifying `Quadrille_table.Types` or `Quadrille_table_server.Protocol`, regenerate TypeScript wire fixtures and re-verify `web/`:
  ```bash
  opam exec --switch=oxcaml -- dune build test/table_server/gen_wire_fixtures.exe
  _build/default/test/table_server/gen_wire_fixtures.exe --write web/src/__tests__/ocaml_wire_fixtures.generated.ts
  cd web && npm run typecheck && npm test
  ```
- Bump the `Async_rpc` protocol version in `lib/protocol/rpc_protocol.ml` on any breaking wire change to RPC request/response types.
- Preserve `Event.Payload.t` `bin_io` constructor tag order in `lib/protocol/event.ml` (only append new constructors at the end so persisted replay journals remain decodable).

## Determinism, Module Boundaries & Formatting

- Every `.ml` file under `lib/*/` must have a sibling `.mli` file (`tools/check_repo_invariants.py` rule C).
- Pure simulation libraries (`lib/core`, `lib/protocol`, `lib/rules_engine`, `lib/goldfish`, `lib/table`) must stay strictly deterministic:
  - Zero ambient `Random.*`, `Time*.now`, or `Unix.gettimeofday` (use `Splittable_random` or explicit state).
  - Zero unsorted `Hashtbl` iteration; sort keys/results or annotate `(* @deterministic-order-ok: <reason> *)` only for provably order-independent resets/aggregations.
- Format all newly added `.ml`/`.mli` files with:
  `opam exec --switch=oxcaml -- ocamlformat --inplace <file>`
  Never reformat untouched legacy files while `(formatting disabled)` is active in `dune-project`.

## Behavioral Regression Gates

- Deterministic simulation testing (DST) replay verification:
  `opam exec --switch=oxcaml -- dune exec quadrille -- pod replay <file> -verify`
  Re-executes recorded steps through `Cr_engine` with runtime invariants enabled and checks bit-identical event digest.
- Offline tactical & political agent evaluation (zero network/LLM calls):
  `opam exec --switch=oxcaml -- dune exec quadrille -- pod eval`
  Run before and after heuristic, prompt, or agent changes to measure legality, tactical optimality, and pact honoring across all five Commander categories.

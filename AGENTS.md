# Quadrille Engineering Guide

Quadrille is an OCaml 5 / Jane Street Core & Async monorepo (`quadrille`) with a React/TypeScript web viewer (`web/`). All verification is local-only (no `.github/workflows/`).

## Toolchain & Fast Iteration Loop

- Always run OCaml commands via the `oxcaml` opam switch:
  `opam exec --switch=oxcaml -- <cmd>`
- Fast package test loop during iteration:
  `opam exec --switch=oxcaml -- dune runtest test/<pkg>`
  (packages: `core`, `goldfish`, `pod`, `refine`, `rules`, `table`, `table_server`).
- Quick cross-stack gate during iteration (invariants, `@check`, `test/rules/boundaries`, wire drift, TS typecheck, Node tests):
  `./scripts/verify.sh --quick`
- Full pre-handoff gate (adds `ocamlformat` on newly added files, full `dune runtest`, and production web bundle):
  `./scripts/verify.sh --fmt-changed`
- Targeted cross-stack gate during iteration (runs `dune runtest test/<pkg>` alongside invariants, wire drift, and web checks):
  `./scripts/verify.sh --pkg <pkg>` (repeatable).
- Release builds & benchmarks: pass `--build-dir=_build_release --profile=release` (gitignored) so release builds never wipe dev `_build/default` artifacts.
- Shared worktrees & compute hygiene:
  - Never run concurrent `dune` commands against the same `_build/`; `scripts/verify.sh` retries briefly on `_build/.lock` contention, and never delete `_build/`.
  - Batch independent fixes and review findings before running full `./scripts/verify.sh --fmt-changed` instead of looping one fix per full verify.
  - Prune merged worktrees promptly (each cold-built `_build/` uses ~1–2 GiB of disk).

## Architecture & Retired Code

- `Cr_engine` (`lib/rules_engine/cr_engine.ml`) is the sole authoritative Commander rules engine.
- Legacy `Core_engine` is permanently deleted. Never reintroduce a `Core_engine` module or reference; `tools/check_repo_invariants.py` rejects any occurrence across `lib/`, `bin/`, `test/`, and `web/src/`.

## Jane Street OCaml, Rules AST & Type-First Design

- **Make illegal states unrepresentable first:** Prefer abstract `.mli` types, closed algebraic/polymorphic variants, labeled arguments, and exhaustive `match` expressions (no `_ ->` catch-alls on AST or validator types) over runtime checks, booleans, or string dispatch.
- **Compose before adding opcodes:** Build cards from `Core_effect.t`, `Continuous_grant`, `Object_filter.t`, `Trigger_event.t`, and `Face_def.t`.
  - For a genuinely reusable mechanic, add a `Core_effect` / `Static_def` brick, wire it into `card_compiler_ir.ml` and `cr_card_validator.ml` (so Sparky learns it), bump `schema_version` when serialized shapes change, and raise the speedbump cap in `test/rules/boundaries/engine_boundaries.ml` deliberately.
  - Reserve `Special_effect` / `Special_static` strictly for idiosyncratic one-off cards—never as a shortcut for standard mechanics.
- **Pure data at engine boundaries; local mutation only when local:**
  - Gameplay modules must read Layer 1–7 `Evaluated_characteristics.t` (never `Printed_characteristics` escapes or card-name string checks).
  - Suspended engine state (`Cr_engine_state`) must remain serializable data (`[@@deriving sexp]`, zero closures) using generic containers (`delayed_triggers`, `play_permissions`)—never card-specific mutable fields on `player_state` or `Cr_object.t`.
  - Self-contained local mutation in isolated deterministic helpers/hot loops is fine when it keeps code simpler.
- **Right tool from the OCaml / OxCaml stack:**
  - **Enforcing invariants & structural gates:** Use module opacity + `ocamlc -stop-after typing` (`test/rules/boundaries/check_types.py`) and `compiler-libs` AST checks (`test/rules/boundaries/engine_boundaries.ml`)—never regex/`ripgrep` as an acceptance gate (`rg` is fine for quick exploratory reading).
  - **Universal engine laws:** Add shrinking `Core_quickcheck` properties in `test/rules/cr_laws_quickcheck_test.ml` for cross-cutting invariants (rollback, layers, hidden info, costs).
  - **OxCaml modes (`local_`, `portable`):** Reserve for allocation/performance hot paths (e.g., `lib/goldfish/`); don't add mode annotations to cold rules/UI plumbing without a measurable need.
- **Scoped clean-sheet edits:** Within your task's seam, replace awkward internal types cleanly instead of adding backwards-compatibility shims or extra flags, while keeping external contracts (`Event.Payload.t` tags, `Async_rpc` versions, wire fixtures, `catalogs/edh_staples.sexp`, and rules test outcomes) sacred and leaving unrelated modules alone.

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

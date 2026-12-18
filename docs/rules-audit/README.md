# Commander rules audit handoff

**Continue from [the prioritized backlog](backlog.md).** The pilot and the first implementation batch are complete on `t3/implement-rules-audit-changes`. The last code revision is `e9cca04`. See [closing verification](findings.md#closing-verification), the [182 original reports](gap-review.tsv) and [two reproducible open failures](counterexamples.md). The rules audit remains open.

## First message for the next thread

> Read `AGENTS.md` and `docs/rules-audit/backlog.md`. Continue the Commander audit on the current branch. Reproduce R43 and R49 from `docs/rules-audit/counterexamples.md`. Use up to three parallel workers with independent review. Use the typed registry report to find related cases and challenge each fix with negative controls. Keep Dune and shared-file changes coordinated. Preserve the catalog and the R3 proposal pending a launch-policy decision. Leave Sparky paused. Run the recorded gates, compare the new seed-42 journal with the handoff baseline and update the evidence.

## Original pilot baseline

The sections below retain the initial scope, historical results and review method. Use the [current baseline and commands](backlog.md#verification) for a new run.

Start from `t3/catalog-remaining-edhrec-cards` or a revision containing its integration with `main` at `d4838e4`. The original review is preserved in `2f19d8d`. Check `git status --short --branch`, `git rev-parse HEAD` and `shasum -a 256 catalogs/edh_staples.sexp` against the [integrated catalog](../catalog-audit/full-audit.md#integration-with-main) before assigning work. Use the same revision for isolated workers. Preserve unrelated edits. The earlier handoff patch and replay predate this integration. Use the integrated reproduction bundle for the updated inventory and journal.

The [catalog audit](../catalog-audit/full-audit.md) reconciled 32,654 names. Supplemental model reviews remain paused. All work below can start offline. The catalog describes approximate goldfish roles. [Cr_engine](../../lib/rules_engine/cr_engine.ml) decides what happens in a game. The connection between them matters because [Deck.infer_effect_spec](../../lib/rules_engine/deck.ml) can turn a broad role into a specific action on a deck-file import.

Track three separate measures.

| Question | Baseline | Evidence needed |
| --- | --- | --- |
| Can a name be resolved? | 32,654 catalog rows and 400/400 playgroup slots | Native loader, identity and metadata audit |
| What implementation is selected? | 301 unique original pod cards all labeled `Full`. The [registered cost fixture](../../test/rules/oracle_costs.txt) has 508 names, including those 301. | Actual lookup route, tier and stated omissions |
| Is play correct? | The [open findings](findings.md) include errors with passing tests and `Full` labels. | Expected behavior from the rule and card text, an executable scenario, its control and independent review |

Use the [November 6, 2026 Comprehensive Rules](https://media.wizards.com/2026/downloads/MagicCompRules%2020261106.txt) and the December 16 Oracle snapshot used by the catalog. Record a rule number and the relevant face of the card, including its Oracle ID when available. Check applicable rulings where the interaction is ambiguous. Treat the [embedded lookup](../../lib/rules_engine/rules_lookup.ml) as a search aid. Record source changes separately when moving to a [newer rules edition](https://magic.wizards.com/en/rules).

## Pilot

Start with one coordinator and at most three simultaneous assignments. The coordinator owns integration, shared test helpers and the findings file. Give each worker one case, its source, allowed files, controls and an explicit stopping point.

| Worker | Assignment | Deliverable |
| --- | --- | --- |
| A | **R1** in `cr_engine_eval.ml` | Reproduce the illegal black payment. Fix the shared mana evaluation, check both consumers and test the reverse case. |
| B | **R2** in `cr_card_dsl.ml` and the smallest necessary effect handler | Exercise Dress Down by casting it. Cover entry, duration and end step. Record any exact remaining omission as `Partial`. |
| C | **R3** in `deck.ml` and the import callers, investigation only | Trace two false effects from import to resolution. Return a failing scenario, all affected callers and a recommendation for distinguishing supported play from approximate simulation. |

Each worker uses its own small scenario module under `test/rules/` or returns a test patch to the coordinator. Reuse existing helpers where practical. Avoid concurrent edits to `cr_rules_test.ml`, protocol types or the same engine module. On a shared checkout, schedule Dune runs through one owner. If scopes collide, the second worker supplies a reproduction and reviews the combined fix. With isolated checkouts, integrate against the latest accepted change and rerun the affected tests.

The [rules test library](../../test/rules/dune) discovers new modules automatically. Its sandbox includes the pod and cost fixture. If a regression needs the actual catalog, the coordinator adds `(file ../../catalogs/edh_staples.sexp)` to the existing test dependencies once. For a pure behavior test, a minimal card fixture may be enough. Include at least one real import for R3. The optional local reproduction bundle from this handoff runs outside Dune's test sandbox and reads the catalog from the worktree.

For R3, prefer an honest unsupported result in rules-enforced play when the text cannot be represented. Preserve intentional approximation in simulation and the current precedence of built-ins and validated extra definitions. Check the actual CLI, preset and table paths before changing a default. Surface any user-visible compatibility decision with examples. Keep the goldfish catalog usable.

**Pilot exit.** Reproduce each case on the agreed base. Have a different reviewer try to falsify each fix with a neighboring case. Integrate the two fixes separately, record the policy decision or open question for R3 and verify the combined tree. Measure review effort, duplicate findings and shared-file collisions before widening parallelism.

**Next assignments.** Once the pilot passes, R4, R5 and R6 can proceed in distinct modules. Keep R5 behind any R3 edits to the loader. Pair R7 with R9, then R8 with R10. If both workers need to change prompt behavior, have one demonstrate the second case against the first patch before extracting anything shared. Use spare capacity for adversarial review. Pause new assignments when unreviewed changes accumulate or failures cross module boundaries.

## How to run the remaining audit

1. **Work through the known failures.** Prioritize hidden information leaks, corrupt or divergent replays, illegal actions, lost choices and wrong outcomes. Then fix incorrect card effects and misleading support claims. A shared mechanism gets one owner and one regression family even if many cards expose it. Resolve the import boundary early so it cannot manufacture apparent card bugs.
2. **Audit the kernel by rule family.** Assign independent investigations across the rows below. Serialize changes to the state machine. For each row, map the applicable rule sections to existing tests, record untested branches, and try to break a passing example by changing a single relevant fact. Check old tests for assertions that codify shortcuts. Search the engine for automatic choices, silent defaults, ignored effects and comments about omissions. Separate unsupported mechanics from violations of supported behavior.
3. **Audit every registered definition.** Start with the four commanders, then cards exercising the repaired mechanisms. Use the 508 names in `test/rules/oracle_costs.txt` as the checklist. The test in `cr_rules_test.ml` compares these names to `registered_card_names ()`. Mark completed names or ranges with the fixture revision and test references. Reconcile added and removed names on every refresh. Include the 207 outside the pod, generated tokens and `companion_faces` in the DSL. Stoneforged Blade is a token. Look up the card that creates it.
4. **Extend to the card pool by shared behavior.** For each legal Oracle ID, classify the route actually available on import. Distinguish built-in, validated extra definition, partial, fallback and unsupported. Group by effect and conditions, then test representatives plus adversarial neighbors before applying a shared fix. Start with the affected fallbacks in R3, older unkeyworded text and cards used in real decks. Include split cards, modal faces, transforms, conditional effects, alternate costs, tokens and cards with no catalog role. A correct sample does not certify the rest of a group. Retain unresolved IDs and unsupported families as explicit follow-up work.
5. **Exercise interactions across families.** Pair high-risk changes with the rules that can alter their outcome. Test replacement plus death triggers, control change plus elimination, layer changes plus legal targets, combat plus priority, private choices plus reconnect. Run existing randomized traces, shrink failures and promote the smallest examples to deterministic regressions. Repeat a previously passing family after a shared fix.

| Area | Inspect first under `lib/rules_engine/` unless noted | Challenge |
| --- | --- | --- |
| Decks and game start | `deck.ml`, `cr_engine_view.ml`, `lib/table_server/rules_deck.ml` | Commander eligibility, identity across faces, singleton exceptions, deck size, partners, mulligans, first draw, 2–4 seats and noncontiguous seats |
| Choices, casting and payment | `cr_engine.ml`, `cr_engine_targeting.ml`, `cr_engine_stack.ml`, `cr_mana.ml` | Legal action enumeration versus execution, targets changing, costs, X, restrictions, mana abilities, declined payments, rollback and priority compression |
| Resolution and zones | `cr_engine_effects.ml`, `cr_engine_zones.ml`, `cr_replacement.ml` | Active and nonactive player order, intervening conditions, simultaneous events, new objects, last known information, attachments, tokens, commander destinations and state-based actions |
| Continuous effects | `cr_layers.ml`, `cr_engine_eval.ml` | Dependency versus timestamp, copy and control, type changes, lost abilities, changing power, counters and stale evaluation caches |
| Turns, combat and results | `cr_engine_combat.ml`, `cr_engine.ml`, `cr_engine_zones.ml` | Attack costs, goad, defenders, blockers, damage assignment, first strike, prevention, cleanup, extra turns, commander damage, elimination and mandatory versus optional loops |
| Definitions and imports | `cr_card_dsl.ml`, `cr_card_validator.ml`, `lib/table_server/card_compiler*.ml` | Compare every clause against actual engine behavior. Test compiled and built-in paths separately, including invalid input, precedence, choices and omission reporting. |
| Players, persistence and clients | `cr_engine_view.ml`, `lib/protocol/`, `lib/pod/replay_journal.ml`, `lib/table_server/rules_session.ml`, `web/src/` | What each seat can see or submit, stale prompts, bot legality, save and resume mid-choice, rejoin, undo, replay compatibility and wire drift. Keep manual table actions separate. |

Use the pinned rules table of contents as a second checklist. Cover general rules and card characteristics (100–399), zones (400s), turns (500s), spell and ability processing (600–616), actions and mechanics (700–734), multiplayer (800s) and Commander (903). Include copying, hidden faces, special card layouts, counters, prevention, repeated choices, simultaneous elimination and illegal-action recovery. Mark other formats and unused variants out of scope with a reason. When a rule spans rows, one worker owns the shared behavior and the others supply counterexamples.

## Evidence and completion

Use one [findings list](findings.md) and the existing tests. A worker returns the case ID, base revision, source, setup, expected and observed actions or events, first failing test, changed files, passing controls and remaining uncertainty. Add a row only for a new cause. Track reviewed ranges and clean results too, so an empty list of bugs cannot be mistaken for completed coverage.

- **Prove the failure first.** Use `Cr_engine.Inspect` to construct the smallest state and enable `Cr_engine.set_check_invariants engine true`. Use `advance` and `apply_action` for the event under test. Putting a card directly onto the battlefield bypasses normal entry. `resolve_all_stack` can stop at a prompt. Assert the acting seat, available choices, zone, cost, stack, events and visibility that distinguish the correct behavior.
- **Exercise the other branch.** Include a legal alternative, a near miss and, for decisions, a wrong-seat or invalid submission. Verify rejection preserves gameplay state and the pending choice. Check hidden information with `Inspect.check_hidden_info_invariant`. Existing [Quickcheck traces](../../test/rules/cr_quickcheck_test.ml), [mana differential tests](../../test/rules/cr_mana_diff_test.ml) and [replay tests](../../test/pod/dst_replay_test.ml) already cover useful properties.
- **Keep fixes small.** Reuse `choose`, `choose_one`, `choose_cards` and `after_choice` in `cr_engine_state.ml` where they fit. Ensure suspended resolutions resume once. Never silently choose for a player. A remaining DSL omission needs `Partial` with a precise reason. A coverage downgrade can be correct. It leaves the underlying issue open.
- **Close on evidence.** A different reviewer checks the rule, control and shared callers. Record the regression test and revision, or the evidence for a duplicate or invalid finding. End each wave with remaining scope, blocked cases and the next owners. Report audited rules, card definitions and unresolved behavior separately. A green suite, a model vote or a replay digest alone cannot establish rules correctness.

**Completion.** Every applicable rule family and every name in the frozen input has a recorded disposition. Use ranges or an exported list of Oracle IDs where individual rows would swamp the findings file. Distinguish verified cases, outstanding failures, unsupported behavior and exclusions. Every accepted fix has a passing regression and review. Keep untested, partial and fallback counts visible. A completed inventory can still have an open implementation backlog. Require zero unresolved failures in the claimed scope before declaring that scope correct.

## Local verification

Run from the repository root. Capture a baseline before changes and keep the journal for comparison.

```sh
opam exec --switch=oxcaml -- dune runtest test/rules test/pod test/table_server
audit_dir="$(mktemp -d)"
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim \
  -pod-file data/playgroup_pod.json -n 1 -seed 42 -concurrency 1 \
  -no-talk -no-rotate -max-turns 12 -save-replay "$audit_dir/before.sexp"
opam exec --switch=oxcaml -- dune exec quadrille -- pod replay "$audit_dir/before.sexp" -verify
```

The integrated branch and a clean copy of `d4838e4` produced byte-identical journals with 199 steps, 3,048 events and digest `c294526f0d3471926c3912f8f3db714c`. The game reached its turn limit. The earlier journal from `2f19d8d` fails on both at step 86 because the recorded seat 3 action no longer matches the prompt. Repeat after changes with a new filename. Verify the old journal too. If a correction changes a decision or digest, inspect the first divergent event, preserve the old evidence and test persistence compatibility explicitly. Avoid refreshing expectations solely to make the suite pass.

Run `opam exec --switch=oxcaml -- dune runtest test/rules` during iteration, the relevant consumer suites, `./scripts/verify.sh --quick` on integration and `./scripts/verify.sh --fmt-changed` before handoff. Follow [AGENTS.md](../../AGENTS.md) for new files, deterministic state, wire fixtures, event compatibility, RPC versions and before/after `pod eval` on agent changes. Use saved inputs and local tests. No model server, new test framework or scheduling service is required.

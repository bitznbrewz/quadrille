# Commander audit backlog

Continue on `t3/implement-rules-audit-changes` from the latest commit containing `e9cca04`, the last code change of this batch. The [findings](findings.md) record the changes, counterexamples and historical results. The [original handoff](README.md) describes the method. Sparky remains paused. Everything here can run locally.

## First assignments

The [original counterexamples](counterexamples.md) were reproduced on `e9cca04` with validated extra definitions. The status below tracks the corresponding regression tests. Use the third assignment for independent review and import evidence. The coordinator runs shared Dune builds, integrates one change at a time and repeats the negative controls.

| Priority and owner | First change | Acceptance checks |
| --- | --- | --- |
| **P0 · A · R43, fixed in Stage 5** | [The loop detector](../../lib/rules_engine/cr_engine_loop.ml) now tracks evaluated power across the battlefield, including creatures other than the trigger source. It compares positions by value and uses the hash only for the draw event. | The [regressions](../../test/rules/mandatory_loop_test.ml) end at power 3 with 89 and 90 life from starts of 51 and 52, both for a self-debuff and an enchantment debuffing its controller’s team. |
| **P0 · B · R49, invalid definitions labeled Full** | In [Cr_card_validator](../../lib/rules_engine/cr_card_validator.ml), check target requirements at the effect that consumes them. Start with direct damage. Apply the same checks through [JSON lowering](../../lib/table_server/card_compiler_ir.ml), direct validation and restored overlays. | Reject `No_target` and `Target_spell` for `Deal_damage_to_target 3`. Accept legal player and permanent targets. Test `May`, `Sequence`, individual modes, triggers, channel, alternate costs and activations. Preserve legitimate affected-player effects and event-derived recipients. |
| **P0 · C · review and R3 decision** | Independently try to falsify both fixes. For R43 compare mandatory growth with a finite stop at 49 or 55. For R49 compare missing targets with correctly bound event data. Then retest the [launch policy proposal](findings.md#r3-decision-proposal) through CLI, preset and room entry points. | Return separate red cases or passing controls, including the first divergent action. Report the actual names and routes affected by the proposed policy. Keep defaults unchanged pending the compatibility decision. |

**R43 second case, fixed in Stage 5.** A life-gain trigger making a Bird and Soul Warden gaining life for its entry now yield a mandatory draw, including when different players control the two sources. The detector groups interchangeable tokens by evaluated characteristics and tap state. It tracks depletion by resource and measures the distance to conditional thresholds using the actual resolution operands, including life gained. The [loop tests](../../test/rules/mandatory_loop_test.ml) cover stops at 49 and 55 Birds, once-per-turn limits, voluntary exits, removal in response, rejected input, lethal damage and library exhaustion. The repetition bound remains a safeguard for the supported rules. It cannot prove termination for arbitrary card programs.

**R49 next cases.** An opposing creature as the target of `Target_player_draws` gave the caster two cards. A creature Aura lacking `aura_target` cast untargeted and fell off. A graveyard alias of Reanimate returned an opposing Swamp. A conditional payment on a self-entry event skipped the affected player. Use a fresh unregistered name for the compiler route. Built-ins take precedence. A prior scan found eight legitimate uses of event data among 107 selected effect occurrences, so a blanket ban on `No_target` would reject valid behavior.

**R3 decision.** The recommendation remains to list unresolved names and block a new rules-enforced match that needs them, with explicit approximate simulation still available. Check normalized built-ins, then validated extras. Preserve saved replay inputs, selected decks and goldfish roles. Today the decklist and table routes can invent different effects. Use Scrap Mastery, Phyrexian Obliterator, Shock and a built-in Lightning Bolt as controls. The original Aesi and Prosper imports have 43 of 80 and 51 of 81 unique names falling back, including their commanders. Resolve the effect on automatic bot fills and on existing saved rooms before switching defaults.

## Use the types to choose a batch

The [registry report](../../test/rules/audit/registered_families.ml) visits typed definitions in name order, including alternate faces, modes, conditional branches, Saga chapters and delayed triggers. Standard output is a TSV with a path to each occurrence. Standard error summarizes how many constructors and cards occur in each family. The report reads the registry directly. It does no Oracle text inference.

```sh
audit_dir="$(mktemp -d)"
opam exec --switch=oxcaml -- dune exec test/rules/audit/registered_families.exe > "$audit_dir/families.tsv"
awk -F '\t' '$1 == "Core_effect" && $2 == "Sacrifice_choice" {print $3, $4}' "$audit_dir/families.tsv"
awk -F '\t' '$1 == "coverage" {print $3}' "$audit_dir/families.tsv" > "$audit_dir/registered.txt"
cut -d '|' -f 1 test/rules/oracle_costs.txt | cmp - "$audit_dir/registered.txt"
```

The schema 5 registry contains 508 names, including Courser of Kruphix and Future Sight. Two runs produced identical TSV output. The audit found 716 `Core_effect` occurrences and 21 `Special_effect` occurrences. It indexes all 112 static abilities under `Static_def` and also breaks out the seven `Special_static` payloads. The [parser boundary](../../test/rules/boundaries/engine_boundaries.ml) counts declared constructors, including unused ones. The [cost fixture](../../test/rules/oracle_costs.txt) supplies ordinary printed costs.

The sacrifice query returns ten occurrences on seven cards. Butcher of Malakir, Dictate of Erebos and Grave Pact affect opponents. Fleshbag Marauder and Merciless Executioner include the controller. Sheoldred's Edict has three modes with distinct filters. Witch of the Moors includes the sacrifice in both branches of an optional graveyard target. Follow the paths to identify which branches can run together.

When adding an instruction, update the validator, compiler and registry traversal. The [typing probes](../../test/rules/boundaries/check_types.py) reject incompatible target domains. Compare each printed face independently to catch missing clauses. Exercise the actual prompts, zones, costs, events and player views.

## Next repairs after P0

The keys below match the [gap review](gap-review.tsv). Counts refer to original reports only. The notes also list related findings from later probes. Reproduce those against current code before editing. Keep any remaining automatic player choice visible with an exact `Partial` omission under [AGENTS.md](../../AGENTS.md).

| Priority and family | Reports | Next scenario and controls |
| --- | ---: | --- |
| **P1 sacrifices** | 7 | Show earlier public sacrifices to later choosers in turn order. The shared handler collects IDs but still uses the same generic prompt. Include multiple controllers, face-down objects and no eligible permanent. Keep hidden discards private. Move the batch only after all choices. Compare [Promise](../../test/rules/gifts_promise_test.ml) and [cost order](../../test/rules/activation_order_test.ml). |
| **P1 payment** | 7 | With K’rrik, four attackers and W plus B available, Batwing Brume spends both automatically. Preserve either color by paying two life for the hybrid black option, and check both life totals and combat prevention. Exercise Gitaxian Probe and Heliod, Vivi at zero power, and alternative convoke and improvise taps. Include the same artifact creature eligible for both payments. |
| **P1 faces** | 8 | Test Vanishing Verse on Burning-Tree Emissary and Giant Solifuge. Preserve both hybrid colors through catalog, table and copy paths. Check Boggart Bog devotion, Sorin's back, The Great Work's legendary and Saga status, Desynchronization and two walkers sharing a type for Role Reversal. |
| **P1 search** | 7 | Separate declining, searching and failing to find. Check shuffle and public reveal for Path, Map, Tribute Mage and Trinket Mage. Check three Forest searches on Snow-Covered Forest and Breeding Pool. Compare Snarl with Volcanic Island and Volatile Fjord, and Drowned Catacomb with Snow-Covered Island and Ice Tunnel. Keep Watery Grave, Urborg and Wastes as controls. |
| **P1 triggers** | 6 | Choose Black Market Connections modes before priority. Test Arcane Denial delayed trigger control, off-turn second spells with Council and Lotho, Frog hitting a walker, counter placement on Exemplar, and third-party damage reducing Chandra's Incinerator. Check Enclave on Struggle for Project Purity after ability loss and radiation with an empty battlefield and command zone. |
| **P1 attachments** | 2 | Offer a legal attachment for an Aura revealed by Chaos Warp. Recheck two simultaneously returning Auras, including a later chooser seeing the first public choice. Compare Umbral Mantle with earlier and later Dress Down. Check Imprisoned in the Moon on Island and Steam Vents for retained land subtypes and removed mana abilities. |
| **P2 subtypes** | 3 | Supply the missing Book, Nahiri and Tezzeret subtypes, including copies and ability removal. The repaired token and loyalty effects have separate tests. |
| **P2 regeneration** | 3 | Model regeneration shields and the prohibition on regeneration before claiming the relevant clauses of Damn, Pongify and Putrefy. Include the overloaded sweep, indestructible and sacrifice controls. |

## Additional work outside the original reports

- **P1 · R49 cost semantics.** Channel and cycling with `{X}` spent zero without asking despite two available mana. Overload with `{X}` and `additional_pay_x_life` chose separate X values. With life-or-discard, the X choice could be offered then rejected despite a legal discard. Bind a single X or reject unsupported combinations at validation. Recheck printed costs independently of explicit compiler fields. On unregistered cards `{C}` and `{S}` accepted red, `{W/B}` refused black and `{U/P}` refused life. See [payment results](findings.md#r49-compiled-payments) for the narrower completed work.
- **P1 · R49 coverage.** Test required unfiltered searches, type restrictions, nonoptional versus optional effects, unknown timing or zone, ignored keywords such as islandwalk, and unsupported or empty input. Reconcile obsolete automatic-choice warnings for scry, surveil, graveyard selection, discard, sacrifice and taxes against actual prompts. A changed label alone cannot close a behavior gap.
- **P1 · R5 admission.** Recheck missing legality metadata by route. An earlier table projection accepted Nadu, Jeweled Lotus, Mana Crypt and Black Lotus when explicit legality data rejected them. Check equivalent names such as Rick and Greymond, isolated back names, the 18 colliding secondary names and copy limits. Partners, companions and pregame color choices need explicit support or rejection. Use pinned data for regression comparisons.
- **P1 · R32, R33, R47 compatibility.** Check older mixed-owner saves at the first changed decision. A matching event prefix cannot establish an identical pending choice. Retain existing rejection of ambiguous paid mulligans. Exercise reconnect at each public and private choice, spectator intent, out-of-date decision IDs and late RPC replies. Binary clients require `join_seat` v3. `submit_speech` stays v2. Preserve all prior event tags.
- **P2 · R4, R27, R34.** Shapeshifter the printed card still needs its own ability. Of 53 token rows across 48 source faces, 20 have source scenarios and 33 only isolated specification checks. Work through [tokens](tokens.tsv) and [companion faces](companion_faces.tsv) on real entry, copy, phasing, removal and replay. Check that a disguised permanent has no rules name even when its UI has a label.
- **P2 · R28, R29.** Test a continuously changing control group against a later transfer, both timestamp orders and a resolved one-shot transfer. For payments, exercise chains beyond four filters, multiple early Signets, nonmana resources and arbitrary ordering of compound costs. Compare small cases to an independently enumerated payment sequence.
- **P2 · game boundaries.** Check starting-player choice, opening-hand actions, simultaneous win and loss, poison, concession, restart, world permanents, merged or melded commanders, departed-player decisions and radiation. Distinguish an actual all-player draw from a turn-limit result in reporting. Record absence of support explicitly.

## What the counts establish

[Registered](registered.tsv) preserves the original `636f26b` status. All 506 names had a first pass, including the 301 distinct names filling 400 original pod slots. The 324 marked `reviewed` had no additional finding in the indicated check. The remaining 182 have one entry each in [gap-review.tsv](gap-review.tsv). Join on `fixture_row` and confirm the name. Use the Oracle ID and original behavior from the registered row. `follow_up` identifies related work only.

| Disposition | Reports | Meaning |
| --- | ---: | --- |
| `tested` | 131 | A regression or recorded probe covers the reported defect. The [front subtype regression](../../test/rules/creature_subtypes_test.ml) covers all 85 missing creature subtype lists. A separate open clause takes precedence in the ledger. |
| `shared` | 8 | The common path or token specification passed. Repeat the exact card and scenario. |
| `open` | 40 | At least one original issue still needs work. The work column identifies the priority and family above. |
| `unsupported` | 3 | The needed regeneration mechanic is absent. |

Treat the eight shared cases as outstanding. They are Basilisk Collar, Expressive Iteration, Golgari Germination, Haliya, Lunar Convocation, Smothering Tithe, The Wind Crystal and True Conviction. Additional findings can affect any row. The two original back-face gaps, Sorin and The Great Work, stay with their fronts. No full-card correctness count follows from this table.

The [408 import ranges](import-ranges.tsv) cover all 32,654 catalog rows once. At the frozen comparison without overlays, 505 chose built-ins labeled Full, none chose Partial and 32,149 used fallback. The 506th registered name is Stoneforged Blade, outside the catalog. The direct and table paths disagreed on 10,691 fallback definitions, including 7,545 outside the earlier catalog change list. These are route differences. Their exact gameplay impact remains untested for most names.

## Kernel review boundaries

| Area in the original plan | Evidence to reuse | Further controls |
| --- | --- | --- |
| Setup and Commander · 100–104, 800, 806, 903 | R5, R6, R30–33. Eleven seat subsets from two to four players, mulligans, first draw, per-commander damage and destinations. | Starting seat, opening actions, paired commanders and late departure. |
| Characteristics and layers · 109–113, 200–399, 611–613 | R13, R16, R19, R21, R27–28, R34–35, R52. Current controller, copy, timestamps, loss of abilities, creature and walker types. | Group dependencies, hybrid colors, printed subtypes, text changes and transformed faces. |
| Zones and state-based actions · 400–408, 603, 610, 704 | R6–8, R12, R14, R23–25, R44–47. Entry and departure batches, owner order, commander decisions, trigger order, prior and current state. | Multiple Auras, mixed public choices, simultaneous losses and other zone-change listeners. |
| Turns and combat · 500–514, 614–616, 800 | R9–11, R26, R31, R37–40, R44, R48. Empty attacks, prevention, damage assignment, goad, taxes, first strike, extra turns, cleanup. | Additional combat steps combined with player departure and multiple replacements. |
| Costs, stack and effects · 106–122, 600–616 | R1, R2, R15–18, R22, R29, R41–42, R45, R49–52. Availability versus execution, active face, cost order, targeting, counters and copies. | Alternate legal plans, event-derived recipients, mode announcement and validation. |
| Mechanics and game results · 700–734 | R4, R27, R30, R34, R43, R51–52. Tokens, copies, hidden faces, mandatory and optional loops, rejection recovery. | Progress with changing powers, increasing resources, choices and repeated triggers. |
| Imports, players and persistence | R3, R5, R20, R32–33, R36, R47, R50–51. Actual loader routes, room tests, saved boundaries, viewer privacy, RPC and web tests. | Migrating old saves, delayed replies and real transport. Manual sandbox undo is separate. |

These are samples within free-for-all Commander. Other formats, tournament policy, ante, team or shared turns, Grand Melee, Planechase and variant influence rules were excluded. Unsupported Commander features above remain in scope for a future implementation decision.

## Verification

Use the [project guide](../../AGENTS.md). Record the starting revision and create a fresh baseline locally before a new fix. Save the before and after journals separately.

```sh
git status --short --branch
git rev-parse HEAD
git merge-base --is-ancestor e9cca04 HEAD
shasum -a 256 catalogs/edh_staples.sexp test/rules/oracle_costs.txt
opam exec --switch=oxcaml -- dune runtest test/rules test/pod test/table_server
audit_dir="$(mktemp -d)"
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim \
  -pod-file data/playgroup_pod.json -n 1 -seed 42 -concurrency 1 \
  -no-talk -no-rotate -max-turns 12 -save-replay "$audit_dir/before.sexp"
opam exec --switch=oxcaml -- dune exec quadrille -- pod replay "$audit_dir/before.sexp" -verify
opam exec --switch=oxcaml -- dune exec quadrille -- pod eval
./scripts/verify.sh --quick
./scripts/verify.sh --fmt-changed
```

Expected at handoff, **233 actions, 3,197 events, digest `169066d3a22a00034901cf7eaea28138`**. The old 199-action input stops at zero-based step 22, as [recorded here](findings.md#closing-verification). Keep the first divergence visible. Offline evaluation is 20/20 legal, 11/20 optimal and four pact violations.

| Pinned input | SHA-256 |
| --- | --- |
| [Catalog](../../catalogs/edh_staples.sexp) | `2dc2b64209e766645756e4ebd62f5912fa86e661141ad914cd86e62bea72bcce` |
| [Oracle cost fixture](../../test/rules/oracle_costs.txt) | `60f89c6fadd06ad758602fe3926319fc627a1a8161d67f6fe3472fd6729445dd` |
| November 6, 2026 rules text used for the audit | `524f5195a1e5f54bb13c735edf399ac717a4458e2713f398d1a3e6877186b829` |
| December 16, 2026 compressed Oracle JSONL used for the audit | `fbb0f7447d0c74cdcbb2b82567754098256a31f02ea9a3c07d499349a3417191` |

The external rules and Oracle files are only needed to repeat source comparisons. The original scenarios, typed inventory and ordinary verification use the checked-in inputs.

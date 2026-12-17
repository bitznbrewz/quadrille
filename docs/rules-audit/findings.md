# Commander rules audit findings

These ten cases were reproduced locally on December 17 and again after integrating `main` at `d4838e4`. The table tracks progress on [the audit](README.md). The observations came from running the engine. The expected outcomes use the [November 6, 2026 Comprehensive Rules](https://media.wizards.com/2026/downloads/MagicCompRules%2020261106.txt) (CR) and the [December 16 Oracle snapshot](../catalog-audit/full-audit.md). Record any different source edition.

| ID | Problem | First owner | Status |
| --- | --- | --- | --- |
| R1 | [Illegal mana options](#r1) | Mana evaluation | Fixed in `83806b1` |
| R2 | [Two missing triggers on a Full card](#r2) | Card definitions | Fixed in `63d2b5a` |
| R3 | [Imported roles invent effects](#r3) | Deck imports | [Policy proposed](#r3-decision-proposal), defaults unchanged |
| R4 | [A printed card resolves as a token](#r4) | Card lookup | Collision fixed in `b098069`, printed ability unsupported |
| R5 | [Ineligible commander accepted](#r5) | Deck validation | Guards in `0e5ce64`, colors in `636f26b`, [import follow-up](#commander-import-follow-up) |
| R6 | [Commander owner loses destination choices](#r6) | Zones and replacement | Fixed in `f476133`, `3a4207a`, `9bfd761` |
| R7 | [Controller loses legend choice](#r7) | State-based actions | Fixed in `05d920b` |
| R8 | [Controller loses trigger order](#r8) | Trigger scheduling | Fixed in `aa36b7a` |
| R9 | [Combat fixes a damage split](#r9) | Combat | Fixed in `0624424` |
| R10 | [Cleanup chooses the discard](#r10) | Cleanup | Fixed in `1c015f1`, reconnect in `d29a976` |
| R11 | [Competing preventions pick a winner](#r11) | Combat and replacement | Combat cases fixed in `80ed346`, `d12a9f6`, `ba696ca` |

## Pilot results

The starting branch was clean at `e75425c`. The integrated catalog, [Oracle snapshot](../catalog-audit/full-audit.md) and local reproduction bundle passed their SHA-256 checks. The rules text identifies November 6, 2026 as its effective date (SHA-256 `524f5195a1e5f54bb13c735edf399ac717a4458e2713f398d1a3e6877186b829`). The three baseline suites passed and the integrated probes reproduced all ten failures exactly. The seed-42 journal before and after R1–R2 was byte-identical to the integrated baseline (199 actions, 3,048 engine events, digest `c294526f0d3471926c3912f8f3db714c`). The quick cross-stack gate passed.

- **R1** · [Land colors](../../test/rules/land_colors_test.ml) first found the forbidden spell at indices 3 and 2 in the blue and black cases. It also caught the missing independent color in the CR 106.7 Orchard example. The fix shares River's current color and follows an opposing Orchard back to independent land colors. Controls cover tapped sources, another seat's land play, Tainted Isle's activation restriction, no-color cycles and a rejected reservation with enough total mana. Front Oracle IDs are `8a83d284-75a0-4901-b7d9-c4b7586ee327` (River), `95560508-7ac9-4be9-8a3f-3c7d5b52807b` (Stone), `27b047e3-0d41-45e2-98e9-9391d7923a1e` (Orchard) and `0222414f-98b5-458a-a0fd-831a66cd8b07` (Isle).
- **R2** · [Dress Down](../../test/rules/dress_down_test.ml) (`c1cbbda0-e02b-4b9c-8669-ea87ca629520`) first had no draw on the stack. Both triggers now use the normal stack. Tests check ability loss and restoration, entering Strix, removal in response, flashing in during an opponent's end step, a recast source and a change of control. See CR 113.7a, 400.7, 513.2, 603, 613 and 701.21a.
- **Review** · Three independent reviews covered the mana, trigger and import paths. No duplicate cases. Shared tests and Dune runs were serialized. R1 survived changes of control, Blood Moon and Urborg. An animated Island under Dress Down exposed a separate basic-land ability issue. R2 passed the removal and timing challenges. The source observations below describe the baseline and are retained for reproduction.

### R3 decision proposal

**Keep catalog inference for labeled simulation. Reject unresolved definitions at the boundary of a new rules-enforced match.** This is a proposal. The pilot does not change defaults or certify any card merely because it passed validation.

| Caller | Current result without extra definitions | Proposed treatment |
| --- | --- | --- |
| [Pod CLI](../../bin/pod_cli.ml) `sim` and `serve` with a deck file | Both call `Deck.of_decklist`, replace a seat and print aggregate coverage. Pod JSON instead carries its own effect specs. | Allow approximate `sim` with named fallback warnings. Check `serve` before opening the authoritative match. Keep existing replay inputs intact. |
| [Refine stages 0, 2 and 3](../../lib/refine/evaluator.ml) and [external pilot](../../lib/refine/external_pilot.ml) | Rules coverage and simulated opponents use the same conversion. Goldfish uses a separate deck type. | Keep estimates available and show the affected names with reported results. Leave [goldfish](../../lib/goldfish/deck.ml) roles unchanged. |
| [Table imports and presets](../../lib/table_server/rules_deck.ml) | Text and Card_ref imports use [Bot_bridge](../../lib/table_server/bot_bridge.ml) text heuristics. A pod preset retains its original engine deck. [Readiness](../../lib/table_server/room_broadcast.ml) reports coverage separately from validity. [Start](../../lib/table_server/room_rules_lobby.ml) accepts a prepared deck regardless of coverage. | Let users load and compile. Recheck the actual prepared deck and selected overlay at readiness and on the server before starting or filling bots. Keep manual play and restoration of recorded sessions separate. |

Check normalized built-ins first, then definitions accepted by `Cr_engine.validate_card_def`. An absent, invalid or fallback definition is unsupported. No text or role should implicitly count as proof of a vanilla card. A validated vanilla definition such as Grizzly Bears can qualify. Keep partial definitions and exact omissions visible, and require explicit acceptance of approximations outside strict play. Configuration and saved overlays need the same validation as a fresh compile. A check in `Cr_engine.create` alone would break synthetic fixtures and legitimate simulations.

The [import controls](../../test/rules/import_routes_test.ml) use a real 100-card Prosper list. Without an overlay the two expected-outcome scenarios failed at the first zone and stack checks below. The [table controls](../../test/table_server/card_compiler_test.ml) independently check each unsupported name and a validated vanilla card. A negative draw was rejected, a partial Obliterator with trample suppressed the invented trigger, and Sol Ring retained built-in precedence. CR 113.3, 602.1, 603.1 and 608.2c distinguish the instructions involved.

| Oracle front | Observed deck-file result | Table fallback | Required in enforced play |
| --- | --- | --- | --- |
| Scrap Mastery · `62dac700-49f7-4745-af67-37d2a81dcebc` | Ring, Stone, Warden ended in battlefield, graveyard, graveyard | External | Unsupported until the three ordered artifact instructions produce graveyard, battlefield, battlefield |
| Phyrexian Obliterator · `41820f91-27cf-41c0-bb5e-9adf6845a6a4` | An ETB destroy trigger appeared against Strix | Direct damage 3 targeting an opponent's creature | Unsupported until it has trample and damage causes the source's controller to choose sacrifices |
| Vampire Hexmage · `fcb2a95b-cef0-4b29-8b2b-538f380aff2b` | Same ETB destroy inference | Vanilla creature | Unsupported until it has first strike and can sacrifice itself to remove counters from a target permanent |

All six text presets ran locally with the pod CLI. With no overlays, the four guild lists and the original pod have zero fallback names. **Aesi has 43 of 80 and Prosper has 51 of 81**, including their commanders. A strict launch check must explain these missing names and exclude ineligible presets from automatic fills. Do not silently replace a selected deck. The R3 exposure counts measure selection only.

Unchanged fallbacks can fail too. Abrade (`f9db72dc-9a5b-48a4-a86e-7464d9a2166a`) can destroy an opponent's enchantment, lacks its damage mode and cannot destroy one's own artifact. Deadly Dispute (`457af74a-02b3-4659-846d-63e482667f34`) draws without a sacrifice or Treasure. Both remain outside verified play.

## Identity and zones review

The lookup, import and zones owners worked separately. The coordinator reviewed the first two changes and a second reviewer challenged the zone continuations. The combined quick gate and rules, pod and table server suites passed. The engine catalog file remains unchanged.

- **R4** · [Token identity](../../test/rules/token_identity_test.ml) isolates the 3/2 token created by Black Market Connections (`d2664f28-49e1-46f8-a863-b217e961a57c`). Changeling applies in layer four before ability loss. Controls include a subtype bonus, Darksteel Mutation, Dress Down, an unrelated name and a printed-card overlay across reload. CR 111.3–4, 613.1d, 613.1f and 702.73a apply. A new native lookup of all 32,654 catalog names at `636f26b` gave **505 Full with matching built-ins, 0 Partial and 32,149 Fallback**. Shapeshifter now falls back. The 3,426 changed fallback definitions from R3 are unchanged as a set.
- **R5** · [Deck imports](../../test/rules/commander_import_test.ml) and [rules lobby tests](../../test/table_server/rules_mode_test.ml) reject Sol Ring (`6ad8011d-3471-4369-9d68-b264cc027487`) before lowering. Checks cover quantity, the entire 100, finite and unlimited copy permissions, front-face eligibility, Grist (`0efb0d7e-dea0-4817-a243-15066e9ef333`), Weatherlight (`73b3682f-396a-4ebe-aaac-6ce3ee36283a`) and Dawnsire (`afc9436b-8cad-4916-929d-ff33a37b42d5`). Paired commanders, sideboards and companions produce explicit errors. Manual tables and synthetic engine fixtures remain available. A serialized deck alone lacks subtype metadata to validate arbitrary custom Vehicles or Spacecraft. See CR 702.139, 903.3–5.
- **R5 color identity** · The [offline checker](../../test/table_server/gen_oracle_colors.ml) compared each pinned legal front to both conversions, including back-face colors. The catalog had 991 incomplete and 24 excess identities. The table path missed 33. [Sparse corrections](../../lib/rules_engine/oracle_colors.ml) require matching metadata and preserve custom definitions. Both paths now match all 32,654 identities. Loading each name with five four-color commanders and 98 Wastes found no remaining color mismatches in 163,265 combinations per path, excluding the commander itself. Eligibility and gameplay are separate checks.
- **R6** · [Commander zones](../../test/rules/commander_zones_test.ml) covers the three original removals, Path to Exile, Rest in Peace, stolen commanders, Fumigate, Chaos Warp, Moonsnare Prototype, counters, control changes, tax and a second state-based check. The owner chooses after a graveyard or exile arrival, before a hand or library move. Players see prior public choices in turn order. An interrupted resolution stays on the stack and completes once. Liesa's front is `2270daaf-252d-40c4-bed5-bd46ae15f041`, Rift `d75b9c82-1b49-4c3e-a1b5-aeef57d6644b`, Grasp `94f0a572-e91c-4b56-a5d1-6cbbeabd210d`, Swords `b1544f21-7e98-461b-aed5-e748b0168c52`. See CR 101.4, 608.2n, 704.3, 704.6d and 903.9.
- **R6 hidden moves** · [Draw controls](../../test/rules/commander_draw_test.ml) cover repeated draws, Brainstorm, Faerie Mastermind and Kwain. To avoid disclosing a commander's position through the deciding seat, a hidden hand/library move can ask a conditional question even if the moving card is ordinary. A replaced draw does not trigger draw abilities or earn Kwain's life. Review caught the second-draw leak and the life gain. See CR 121, 614.6 and 903.9b.

The new seed-42 journal verified at `636f26b` with 211 actions, 3,048 events and digest `0c03e1a6a858c6be8fa812cbf6207999`. The original journal still decodes but lacks a seat 0 decision at step 22, before its recorded seat 2 action. Retain the matching engine revision to replay it. The evaluation scores were identical. Next assignments are the legend rule and combat damage with separate persistence review, then trigger order and cleanup.

## State-based actions, combat, triggers and cleanup

The coordinator serialized the state machine changes, with separate reviews of simultaneous losses, combat, trigger scheduling and persistence. Review caught a control grant ending too soon, an omitted ordering choice for prevention, and two ways a changed private decision could be invisible in an event-only replay check. There were no conflicting worktree writes. Baseline examples below remain descriptions of the original failures.

- **R1 follow-up** · [Land abilities](../../test/rules/land_ability_test.ml), `1f27506`, separates effects that set land types in layer four from ability removal in layer six. Both direct payment and reflection lose the intrinsic mana ability on an animated Island under Dress Down. Controls cover Urborg, Blood Moon, Humility, summoning sickness, Tainted Isle and later grants. See CR 106.7, 302.6, 305.6–7 and 613.1.
- **R6 persistence** · An altered or omitted final commander exile answer could leave the event digest unchanged. [Replay inputs](../../test/pod/commander_replay_test.ml), `99617a7`, now have an optional step checksum. It detects those edits even when events agree. Old S-expressions and JSON still decode. This checks consistency, not authenticity.
- **R7** · [Legend choices](../../test/rules/legend_choice_test.ml), `05d920b`, keep either Liesa, including a stolen or tapped copy. The controller makes the choice and cards go to their owners. Multi-seat and multiple-name decisions, zero toughness, lethal damage, indestructible, a simultaneous dying witness, phased copies and a departing player all use one pre-event battlefield. Review reproduced a spurious choice when control reverted to a player whose copy was already dying. See CR 101.4, 704.3, 704.5f–j, 704.7–8 and 800.4.
- **R8** · [Trigger ordering](../../test/rules/trigger_order_test.ml), `aa36b7a`, permits both orders for Soul Warden (`f3fad295-1af2-4ecc-8546-b121ad6be27b`) and Baleful Strix (`37688720-03de-4eca-a82d-a0afe8d58adc`). At one life, reversing Zedruu (`514179c0-a50b-4565-8e71-9dad256edd85`) and Phyrexian Arena (`ee579a32-a048-4335-b966-231ba731cdea`) changes survival. A controller finishes targeting before the next placement. The Great Work's final chapter (`4b1da9aa-a30c-44b8-a10e-f9dc3fe70b6f`, reverse) exercises the second pass with an explicit partial Historian's Boon fixture (`ce1e6ae2-78c1-4bc6-bb73-bb025dd67a90`). Ward caused by those announcements waits until the following round. Review also tested two separate wards and a target becoming unavailable. See CR 117.5, 603.3b–d and 702.21.
- **R9** · [Damage assignment](../../test/rules/combat_assignment_test.ml), `0624424` and `ae450c5`, covers all five splits, illegal submissions, departed blockers and planeswalkers, trample with marked damage or deathtouch, large powers, changing first and double strike, and a blocker whose attacker departed. The first check consumes deathtouch even if indestructible prevents destruction. Losing indestructible afterward still exposes lethal marked damage. See CR 509.1g, 510, 702.2, 702.19 and 704.5g–h.
- **R10** · [Cleanup](../../test/rules/cleanup_discard_test.ml), `1c015f1`, lets the active player choose the discard and graveyard order before removing damage and expiring effects. Tests cover Opt (`713332c1-5bd8-400f-bfff-c1ca0697a043`), Bloodchief Ascension, another cleanup after Khârn's draw, and both timestamp orders for Twenty-Toed Toad (`cce643fb-cd88-457c-8f13-c203554df675`) with Reliquary Tower or Sea Gate Restoration. [Server restore](../../test/table_server/restart_rejoin_test.ml) retains the same private options for eight Islands and replays the physical card chosen. The [web test](../../web/src/__tests__/rules_reconnect.test.tsx), `d29a976`, caught a hand and options persisting across disconnect. It now checks reconnection as a spectator and late frames before a fresh owner prompt. See CR 402.2, 404.3, 514.1–3, 613.11 and 701.9b.

### R11

**Competing combat prevention effects produced different outcomes.** [Prevention tests](../../test/rules/combat_prevention_test.ml) cover Batwing Brume (`fc8247f5-f7b2-4fc4-a9ea-90babad5fa42`) against Khârn (`3246eff5-8739-469f-a401-e5de927dd6bb`) or a creature taught by Sokrates (`f4a9d567-513b-487e-afed-c6e6513a7862`). Only one selection transfers control or produces draws. The affected player chooses the effect and, if necessary, which prevention decision comes first. Damage waits for all answers. Simultaneous hits on one Khârn cause one transfer. Multiple recipients are chosen before changing control. See CR 101.4, 120.4, 510.2, 615.5, 616.1 and 700.1 (`80ed346`, `ba696ca`). Sokratic Dialogue follows ability removal and current control, and Nelly (`7ef5b2b6-86da-4e4a-9456-dcbb878936c4`) draws in active-player order under CR 121.2c (`d12a9f6`). Other replacement classes still need separate examples.

### Replay comparison

The three consumer suites and quick gate passed at `1c015f1`. The baseline journal still fails at step 22. Of the original 199 actions, none was removed or reordered. The first changed canonical event at the commander wave was 731, on turn 5. Nine destruction records no longer predict the owner's optional command-zone return. Five combat summaries moved ahead of lethal state-based actions at the combat wave, starting at event 1,249 on turn 7. Later scheduling changes preserved the entire combat-wave event sequence.

| Seed 42, 12-turn limit | Actions | Events | Verified engine digest |
| --- | ---: | ---: | --- |
| `d12a9f6` through combat | 211 | 3,048 | `09265c96b9337c6f7694e5775b779705` |
| `aa36b7a` plus 11 trigger orders | 222 | 3,048 | `09265c96b9337c6f7694e5775b779705` |
| `1c015f1` plus 8 cleanup decisions | 230 | 3,048 | `09265c96b9337c6f7694e5775b779705` |

The offline evaluation stayed at 20/20 legal, 11/20 optimal and four pact violations. Next assignments cover the 506 names at fixture revision `636f26b`, beginning with an ownership assertion in a borrowed Approach of the Second Sun, printed subtypes, the four commanders, and hidden simultaneous discards. The kernel review tracks additional branches separately from these examples.

## Registered definitions and import coverage

The four workers split the [cost fixture](../../test/rules/oracle_costs.txt) at `636f26b` into disjoint sets. Its SHA-256 is `60f89c6fadd06ad758602fe3926319fc627a1a8161d67f6fe3472fd6729445dd`. [Registered evidence](registered.tsv) gives the fixture line, face, Oracle ID, catalog line, pod frequency, rule or behavior checked, test or probe, additional face and later work by finding number. All 506 names appeared once. The 301 in the original pod account for 400 slots. The other 205 include the Stoneforged Blade token (`0c14074c-58b0-4497-a0c3-9f2a28536964`), identified from Nahiri, the Lithomancer's related cards. It has no deck import row.

| Owner's slice | Fronts | Reviewed | Gap |
| --- | ---: | ---: | ---: |
| Lands, including the R1b correction | 103 | 81 | 22 |
| Creatures, including the four commanders | 174 | 82 | 92 |
| Instants and sorceries | 115 | 80 | 35 |
| Other permanents and Blade | 114 | 81 | 33 |
| **First pass** | **506** | **324** | **182** |

These are frozen observations. **Reviewed** means the indicated source comparison or scenario revealed no additional problem in that behavior. **Gap** includes shared causes, such as missing subtypes, and can remain after a related fix. A reference in `follow_up` identifies subsequent work. Neither status certifies every clause. None of the 506 has exhaustive behavior coverage. Keep all rows available for controls, including cards whose only existing test was a cost check. Line numbers in the TSV refer to the audit base. Native probes used invariant checks with fixed inputs. Battlefield setup alone does not test entry. For example the land review separately played 163 entry cases, exercised mana and reflection on 103 fronts and nine land backs, and returned all nine to hand. The other permanent review also exercised Harnfel, Sorin and The Great Work. The twelve back observations add no new names. Heliod's transformation is covered with R13. Face-down creature and Food are auxiliary definitions. Check their identity and abilities with the token work below.

### R3 import ranges

[Import ranges](import-ranges.tsv) partitions lines 1–32,654 of the [catalog](../../catalogs/edh_staples.sexp) at SHA-256 `2dc2b64209e766645756e4ebd62f5912fa86e661141ad914cd86e62bea72bcce`. Ranges are inclusive and can be joined to `catalog_row` in the integrated bundle's `card-routes.csv` for Oracle IDs. Expanding and sorting produced exactly those 32,654 rows once each. The join was checked by Oracle ID against all legal records in the December dump. Read both TSV files with literal tabs, without quote processing. A dash is inapplicable. Each of the 407 fallback groups has a pair of inferred effect specifications, three effective-definition difference flags and a count without catalog keyword annotations. The comparisons use `Card_def.equal` on the two named routes. `old` denotes the pre-reconciliation expansion in R3. The single built-in group ignores unused fallback specifications.

At `636f26b`, 330 valid batches through `Rules_deck.of_card_refs` agreed with two passes of `of_preset` using pinned front names and full names and an offline resolver. Each route and direct `Deck.oracle_card_of_catalog_entry` selected **505 built-ins labeled Full, 0 Partial, 0 overlays and 32,149 unresolved fallbacks**. The direct lookup and historical difference flags matched again at `695cda3`. There is no separate unsupported tier at this boundary. No live lookup or arbitrary overlay is certified. Raw `Bot_bridge` conversion differed from the enriched table identities 1,826 times. Enrichment corrected these. The printed name SP//dr, Piloted by Peni (`722ab6e4-a2e0-4aaa-a050-7b6436e22b40`) was truncated to SP by catalog front splitting.

- 20,315 catalog and 24,951 table fallbacks equaled the base definition. Type, cost and keyword metadata can still affect play. **10,691** effective definitions differed between imports. Of the 3,426 changed in R3, table definitions matched the reviewed catalog 280 times, the old one 2,039 times and neither 1,107 times. Another 7,545 diverged outside that change list.
- In invariant-enabled games at seed 842 the table's Shock dealt three instead of two. Lightning Strike correctly dealt three. Neither catalog version could target a player. The built-in Lightning Bolt dealt three in both. A table Obliterator required a creature target and dealt no damage, while Scrap Mastery left the battlefield and graveyard unchanged. Day of Judgment worked against the same creature. These are counterexamples to relying on the selected role or agreement between imports.
- Independently of inferred effects, 150 tested sorcery fronts mentioning flashback acquired Flash in table metadata. These produced 134 illegal upkeep offers. Removing Flash alone reduced them to zero and preserved all 134 main-phase offers. Sixteen cards with neither offer still require investigation. The Full Faithless Looting reproduced the timing error. Tormenting Voice was a negative control. See CR 307.1, 702.8 and 702.34.

### R12–R19

The Oracle IDs in [registered evidence](registered.tsv) apply to the fronts below unless a back is named. The source, test and integration owners reviewed R12–R14 separately. R15–R19 were referred for independent review after the combined suite.

| ID and owner | Failure and change | Controls |
| --- | --- | --- |
| R12 · Resolution · `cd8e1c8` | [Approach](../../test/rules/approach_test.ml) borrowed via The Great Work entered the caster's library and tripped an ownership invariant. A copy could move the original. Only the spell card moves, to its owner's library, before gaining life. CR 400.3, 401.7, 608.2c, 707.10. | Short and long libraries, delayed destination choice, copy, first cast countered then a winning hand cast. |
| R13 · Types · `fefc102` | [Creature subtypes](../../test/rules/creature_subtypes_test.ml) were missing on 85 fronts. Check all 174 registered creature fronts and 76 pod entries against the catalog. CR 205.3m, 302.3. | All four commanders, Soldier bonus with a non-Soldier, God restriction, Heliod's back, Coveted Falcon face up and down, attached Reality Chip. |
| R14 · Zones · `fc0a225` | [Flashback](../../test/rules/stack_exit_test.ml) let Sink into Stupor return a spell to hand. Flashback replaces any stack exit. The Great Work and Torrential Gearhulk replace only graveyard destinations. CR 702.34a. | Ordinary return, two permissions on the same card, a library destination, resolution and Negate. |
| R15 · Damage · `f5f5735` | [Ghyrson](../../test/rules/commander_front_test.ml) triggered on his own point of combat damage because the source label changed. Use the source object. CR 120.7. | Waker of Waves, a different attacker and the unblocked source. Zedruu also correctly counted donations on resolution. |
| R16 · Characteristics · `c0aac78` | [Golbez](../../test/rules/commander_front_test.ml) drained two instead of eight for Master of Etherium and two instead of seven for Psychosis Crawler. Evaluate those two star powers outside play. CR 208.2a, 601.2f, 608.2h. | Death's Shadow stays 13 in the graveyard. Goreclaw and Spellbreaker test the spell before and after payment. Other characteristic-defining abilities need separate review. |
| R17 · Casting · `c8ed42f` | [Liesa's third cast](../../test/rules/commander_front_test.ml) paid four life at once. Check affordability for four, then pay two twice under CR 119.4, 603.2c, 903.8 and the [Commander Legends ruling](https://magic.wizards.com/en/news/feature/commander-legends-release-notes-2020-11-06). | Insufficient life, two Vilis triggers and existing one-tax scenarios. |
| R18 · Mana · `5ca5fed` | [Multiple activations](../../test/rules/mana_event_test.ml) collapsed damage or payments into one event. Track each activation separately. CR 119.4, 120.7, 605.3b. | All seven registered pain lands, five Talismans, four Horizon lands, Spire of Industry, Font of Agonies, K'rrik, colorless activations and Ancient Tomb's single two-damage event. |
| R19 · Timestamps · `695cda3` | [Simultaneous return](../../test/rules/cleanup_discard_test.ml) from Grasp imposed a fixed winner between Twenty-Toed Toad and Folio. Controllers choose relative timestamps in active-player order before placement. CR 101.4, 613.7m, 613.11. | Both cleanup limits, stolen Folio, invalid indices and seat, delayed Gift token, Ghalta, multi-land searches and randomized entry payments. |

At `5ca5fed` the quick gate passed and seed 42 verified with 230 identical actions and 3,049 events, digest `560a6dfd0a8921d52d7b7c749600231e`. The first change was the source name at event 190 on turn 2. Three mana damage records now identify the source and one turn-10 payment at event 2,214 became two (43 → 41 → 39). The baseline still stops at step 22. Evaluation was unchanged. The three consumer suites passed at `695cda3`. Next owners cover current planeswalker types, source-specific lifelink, table keywords and simultaneous private discards.

### Commander import follow-up

At `0135e63`, [expanded pod JSON and decklists](../../test/rules/commander_import_test.ml) and [table imports](../../test/table_server/rules_protocol_test.ml) reject the three unsupported CR 903.4b pregame choices. All three had started without a color and 99 Wastes. The only commander eligibility changes across 32,654 legal Oracle IDs were Clara Oswald (`542eae01-058d-4959-92a8-49d6b1e33ecd`), Faceless One (`ef220170-c01a-4ca5-b887-f248c50227ee`) and The Prismatic Piper (`b2aeee90-7b8d-47a6-9167-cc21f7fbfd43`). They remain eligible in Weatherlight's 99. A single Tymna still starts. All ten bundled decks passed all three test routes.

- R5 · Import owner and independent integration. Six initially failing test groups plus two further token cases. External pods now check expanded size, duplicate fields, one commander, quantities, sideboard, identity and copy limits. Singleton comparison normalizes whitespace and apostrophes, with no collisions among the frozen fronts. Conflicting copy permissions respect the stricter record in either order. The Void (`043649a9-1e76-48c0-9ba2-e7690d764d62`) could enter the command zone as a token. Reject explicit token metadata before lowering, including double-faced tokens (CR 108.2b, 111.6, 903.5).
- R5 · `9f1682d`. The [exporter test](../../test/rules/export_playgroup_test.py) showed that two declared commanders became identical to a legal single commander with the partner in the mainboard. Reject the second declaration, malformed entry and quantities other than one at the source. The external deckbuilding checkout was unavailable. The test uses the exporter's section syntax and the four previously exported decks pass runtime checks.
- Open. No automatic mapping of equivalent printings or isolated back names. Rick and Greymond can evade singleton checking if one is unresolved. Eighteen secondary names collide with independent fronts. Unrecognized text, absent metadata, ban-list updates, Rulebreakers, partners, companions and pregame color selection remain separate issues. Short in-memory test scenarios retain their original setup contract.

### R20–R25

| ID and owner | Failure and change | Controls and review |
| --- | --- | --- |
| R20 · Table import · `5c7b781` | [Faithless Looting](../../test/table_server/rules_protocol_test.ml) was offered in upkeep because Flashback matched Flash. Reach reminder text granted flying. Read printed keyword lists separately from references, reminders, grants and conditional text. CR 113.2c, 207.2a, 307.1, 702.8a, 702.34a. | Compared all 33,500 faces. Only keywords changed on 4,414 fronts (35 built-ins) and 96 other faces. Retained 619 front and one other printed Flash abilities and ten unconditional timing permissions. Of 150 flashback sorceries, 134 lost an illegal upkeep offer, 16 already had none, and all retained the same main-phase counts. This does not implement conditional Flash or validate all timing permissions. |
| R21 · Continuous effects · `01baecc`, `3516aee` | [Imprisoned in the Moon](../../test/rules/planeswalker_type_test.ml) left Tezzeret attackable and damageable as a planeswalker. Read current types for targets, combat, damage and zero loyalty. Stop inventing Artifact or Enchantment on fronts with other types. CR 120.3c,e, 205.1, 506.4, 608.2b, 704.5i. | Torque in response, both creature and walker, Edict, Liberator, Statuary and rechecking Bolt. Independent pass found no remaining front keyword disagreement among 505 registered cards after R20. Alternate faces and other type-changing effects need separate tests. |
| R22 · Mana · `e0a0eab`, `9ab39cc`, `605a70a` | [Payment tests](../../test/rules/mana_event_test.ml) found that the new per-source path could charge the last life after lethal damage. Greed, K'rrik and Liesa could also spend life no longer available. Model life payments before damage when legal, and the amount due after mana activations. Account for damage prevention, life-gain changes, and alternative plans for Bitter Triumph and Toxic Deluge. CR 119.4, 601.2b,g–h, 602.2, 614–615. | Tomb, Silent Clearing, Caves, Treasure, Vortex, Wind Crystal, rejected choices and current resources. Corrected the old brute-force reference which also ignored damage. The initial fix matched 350,000 solver comparisons. Independent review at `e0a0eab` found agreement on 178,560 direct payments and 4,960 X maxima. In 47 paired engine cases, three improved. The Vortex exception led to the second fix. Filter ordering, reservations and overlapping taps still need work. |
| R19 · Zones · `79f4b83` | [Exiling two Grasps](../../test/rules/simultaneous_exile_test.ml) together returned permanents in two batches. Preserve one return and one relative timestamp decision per controller. CR 610.3d, 613.7m. | Farewell and a third Grasp. This extends R19 to a simultaneous departure. |
| R23 · Resolution · `1179ce6` | [Farewell](../../test/rules/simultaneous_exile_test.ml) executed modes in submission order. Apply selected modes in printed order. CR 608.2c. | Both orders of the same selection. Torque makes Grasp an artifact and releases Toad before the creature mode. |
| R24 · Zones · `f27d420` | [Imotekh](../../test/rules/graveyard_departure_test.ml) saw too many, too few or its own return. Check the pre-move state once per affected graveyard, including cast and activation costs. CR 601.2a, 602.2, 603.2c, 603.10a. | Reanimate with and without a prior Imotekh, Emry, Psychic Frog, two artifacts in one graveyard and artifacts in separate graveyards. |
| R25 · Triggers · `3265091` | [Rest in Peace](../../test/rules/graveyard_departure_test.ml) exiled graveyards immediately on entry. Stack the triggered ability separately from the static replacement. CR 603.6a, 614. | Opt and Boomerang in response, including resolution after the source leaves. |

Independent review of R15–R19 confirmed the Ghyrson source distinction including two same-name sources, Golbez's changing artifact count across a response and suspended commander choice, and separate K'rrik, Liesa and Vilis events. R19 and R23–R25 were also sent for a combined zone-order check. Quick verification, seed 42 and offline evaluation at `3265091` and `9f1682d` matched `5ca5fed`. The original step-22 incompatibility remains.

## Shared setup

Use a fresh engine per case. Load [the pod](../../data/playgroup_pod.json) with `Deck.load_pod_json`. Use game ID 1, seed 808 and `~enable_talk:false`. Enable `Cr_engine.set_check_invariants t true`, set `Inspect.set_hold_priority` for every seat and set seat 0 to `Precombat_main` unless specified. Take regular cards from the pod. For a catalog card, use `Catalog.load_sexp_file`, `Catalog.find` and `Deck.oracle_card_of_catalog_entry` with no overrides.

Use `Inspect` to place initial objects and supply mana. Choose the cast by instance ID and target in the priority prompt, then pass in seat order until the observed event or a decision. Assert the prompt type **before** passing. A missing decision can leave the expected final state by accident. Keep the first failing assertion when turning each reproduction into a test. Check existing tests before changing an expectation.

## R1

**[Fellwar Stone](https://scryfall.com/card/mbc/74/fellwar-stone) and [Exotic Orchard](https://scryfall.com/card/trc/528/exotic-orchard) see both colors of [River of Tears](https://scryfall.com/card/mkc/283/river-of-tears).** In seat 1's first main phase put River under seat 3's control, as the only opposing land. Nobody has played a land this turn. Give seat 1 just the Stone, Bloodchief Ascension and Opt. Repeat with Orchard replacing the Stone.

Both spells were offered in each run. Only Opt should be castable. CR 106.7 evaluates what the ability would produce on resolution now. [`opponent_land_colors`](../../lib/rules_engine/cr_engine_eval.ml) supplies both colors, while the River's own evaluation considers lands played. Test the River controller playing a land, a different seat playing one, a tapped River, and mutually dependent Orchards. Island and Swamp controls already offer only the correct spell. Check actual payment and rejection as well as enumeration.

## R2

**[Dress Down](https://scryfall.com/card/mh2/39/dress-down) has a `Full` definition.** Cast the catalog card with two blue mana before the end step. It drew zero cards and stayed in play after reaching the end step with the stack empty. See [the DSL registration](../../lib/rules_engine/cr_card_dsl.ml) and CR 603, 513 and 613.

Assert a draw trigger on entry, a one-card draw on resolution and a sacrifice trigger at the next beginning of an end step. Test ability loss and restoration on an existing creature and a later arrival. Casting during an end step must wait for the following end step. Check removal in response to the draw. Never use direct battlefield placement for the cast under test.

## R3

**A catalog role can become a different spell.** Trace [`infer_effect_spec`](../../lib/rules_engine/deck.ml) through [`fallback_def`](../../lib/rules_engine/cr_card_dsl.ml) from [pod deck import](../../bin/pod_cli.ml). Compare with the [table loader](../../lib/table_server/rules_deck.ml), a validated extra definition and a built-in. The direct catalog path produced these results.

- Cast [Scrap Mastery](https://scryfall.com/card/cm2/116/scrap-mastery) with Sol Ring in play, Fellwar Stone in your graveyard and Soul Warden opposite. The Ring stayed, the Stone stayed buried and the Warden died. Correct resolution sacrifices the Ring, returns the previously buried Stone and leaves the Warden alive.
- Cast [Phyrexian Obliterator](https://scryfall.com/card/one/105/phyrexian-obliterator) opposite Baleful Strix. An entry trigger to destroy a creature appeared without damage. The real trigger requires damage and makes the source's controller choose permanents to sacrifice. [Vampire Hexmage](https://scryfall.com/card/2xm/112/vampire-hexmage) received that same invented entry effect on lookup.

Run `Cr_card_dsl.lookup` on every converted catalog entry, with no extra definitions. The [integrated catalog](../catalog-audit/full-audit.md#integration-with-main) produced 32,148 fallback definitions, 506 labeled Full and zero Partial. Of the 506, only 505 passed `has_builtin` (see R4). Comparing `Card_def.equal` against the 32,654-row fast expansion **before reconciliation**, 3,426 fallback definitions changed. These counts measure exposure. They do not establish which definitions are correct. The base Git commit lacks the expansion and cannot reproduce the comparison alone. The comparison input is `before.sexp` in the local reproduction bundle, SHA-256 `dd2736d0a4812a5e70c4558407e8de86555467e324f3a2076a68a0884eec2c06`.

In the bundle's `card-routes.csv`, filter `changed_fallback = 1` to get 1,351 original cards and 2,075 expansion cards. Of these, 1,765 lack keyword annotations. Group by `effect_family` and claim disjoint Oracle IDs. Start with effects that can remove another player's objects. Compare unchanged examples in the same family to catch longstanding errors.

| Inferred effect | All fallbacks | Changed | First question |
| --- | ---: | ---: | --- |
| Destroy nonland permanent | 3,089 | 911 | Is the real target restricted or the action a sacrifice, bounce or exile? |
| Destroy creature on entry | 1,808 | 700 | What causes the effect, who chooses and when? |
| Destroy all creatures | 921 | 298 | Which objects and players are affected? |
| Draw on entry | 3,032 | 830 | Is this an activation, delayed trigger or selection instead? |
| Draw cards | 970 | 238 | Who draws and how many cards change zones? |
| Counter spell | 509 | 31 | Does the effect require a particular spell, payment or ability? |
| Basic or dual land | 1,050 | 84 | Can this land actually make those colors now? |
| Mana rock | 455 | 68 | Can this permanent produce spendable mana repeatedly? |
| Vanilla creature | 20,314 | 266 | Which instructions or noncreature types were lost? |

Before changing a default, identify which callers promise rules enforcement, which explicitly allow approximations, and what users learn about unsupported cards. Show a safe result for each example in each supported mode. Include a known built-in, a valid overlay, an invalid overlay and a vanilla card as controls. Do not rewrite goldfish roles to patch engine behavior.

## R4

**[Shapeshifter](https://scryfall.com/card/me4/226/shapeshifter) collides with a token.** Look up Oracle ID `82a6d89d-9215-4540-b7d5-26cdd6afb05b` via the catalog. [`companion_faces` and `lookup`](../../lib/rules_engine/cr_card_dsl.ml) give it changeling and Full coverage despite `has_builtin` being false. The printed card has a number choice from 0 through 7 on entry and an optional new choice on upkeep. Its power is that number and toughness is seven minus it. Keep the [Black Market Connections](https://scryfall.com/card/msc/155/black-market-connections) 3/2 changeling token working. Test identity in both directions, including after a save and reload. Report an unsupported printed effect honestly until implemented.

## R5

**Sol Ring can lead a Commander deck.** Pass `"Commander: Sol Ring\nDeck:\n99 Wastes\n"` to `Decklist.of_string`, [`Deck.of_decklist ~catalog`](../../lib/rules_engine/deck.ml) and `Deck.replace_seat` for seat 0. The resulting commander was marked legendary and a creature. `Cr_engine.create` succeeded. Reject the ineligible commander at import and preserve original characteristics. CR 903.3–5 includes alternate eligibility, color identity and composition. Cover eligible Vehicles, Spacecraft with a power/toughness box, explicit exceptions, paired commanders and singleton exceptions. Inspect extra commanders in [the table loader](../../lib/table_server/rules_deck.ml). Keep synthetic scenario decks usable.

## R6

**Commander moves skip the owner's decision.** Cast Liesa from seat 1's command zone with three white and two black mana. From seat 0, target her with Cyclonic Rift, Infernal Grasp and Swords to Plowshares in separate games. All three returned her to the command zone without prompting. Inspect [zone movement](../../lib/rules_engine/cr_engine_zones.ml) and [replacement](../../lib/rules_engine/cr_replacement.ml).

Under CR 903.9a and 704.6d, preserve the move to graveyard or exile and offer the owner the subsequent state-based choice once. Test death triggers and declining without a later repeat. For hand and library, test the optional replacement at the time of the move under CR 903.9b. Include stolen commanders, wrong-seat submissions, commander tax and existing [commander regressions](../../test/rules/cr_rules_test.ml).

## R7

**The legend rule always kept the newer copy in the test.** Put two noncommander copies of Liesa under seat 0's control. The first is untapped and owned by seat 0. The second is tapped and owned by seat 1. Advance. The older copy went to the graveyard before a priority prompt. Under CR 704.5j the controller chooses which remains. Test both choices, correct owner destinations and simultaneous [state-based actions](../../lib/rules_engine/cr_engine_zones.ml) under CR 704.3.

## R8

**Triggers stack without a controller choice.** With Soul Warden in play, cast Baleful Strix under the same controller. At priority the Warden trigger was above the Strix draw with no order prompt. Permit either order under CR 603.3b. Check [pending triggers](../../lib/rules_engine/cr_engine_zones.ml), multiple controllers in active-player then nonactive-player order, the second pass for abilities triggered by abilities triggering, and a single trigger with no redundant prompt. Use a second case where reversing the order changes the outcome.

## R9

**The attacker cannot choose the damage split.** Use a vanilla 4/4 attacking seat 1 and two vanilla 1/2 blockers. Submit the attack and both blocks. [Combat](../../lib/rules_engine/cr_engine_combat.ml) assigned two damage to each and killed both without asking. CR 510.1c also allows putting all four on one. Test both outcomes, illegal totals, a blocker disappearing, trample and a second damage step after first strike. Check recipients and totals before simultaneous damage.

## R10

**Cleanup chooses a card for the active player.** Add Opt to seat 0's seven cards. Start the end step and pass. [Cleanup](../../lib/rules_engine/cr_engine_combat.ml) reduced the hand to seven and put one card in the graveyard without a choice. Under CR 514.1–3 and 701.9b the player chooses the discard before end-of-turn effects expire. Check both selections, hand privacy during the prompt, no maximum hand size, cleanup triggers, another cleanup when required and reconnect mid-choice.

## Follow-up investigations

- Find two real, competing replacements with different outcomes before changing the default chooser in [replacement handling](../../lib/rules_engine/cr_replacement.ml). Distinguish player ordering from mandatory precedence under CR 616.
- Check [embedded rule citations](../../lib/rules_engine/rules_lookup.ml) against the pinned edition. In particular, loops are in CR 733, and CR 704.5f distinguishes zero toughness from destruction under 704.5g. Test the engine separately from its explanation.
- At the end of each wave, update this file with the revision, owners, reviewed rule sections and card ranges, regression names, unresolved omissions and the next assignments. The reproductions above provide no exhaustive coverage of a family.

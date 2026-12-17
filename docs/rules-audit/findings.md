# First cases for the Commander rules audit

All ten cases below are **open**. Each was reproduced locally on December 17 and again after integrating `main` at `d4838e4`. They give [the audit](README.md) a starting point. The observations came from running the engine. The expected outcomes use the [November 6, 2026 Comprehensive Rules](https://media.wizards.com/2026/downloads/MagicCompRules%2020261106.txt) (CR) and the [December 16 Oracle snapshot](../catalog-audit/full-audit.md). Record any different source edition.

| ID | Problem | First owner | Status |
| --- | --- | --- | --- |
| R1 | [Illegal mana options](#r1) | Mana evaluation | Pilot A |
| R2 | [Two missing triggers on a Full card](#r2) | Card definitions | Pilot B |
| R3 | [Imported roles invent effects](#r3) | Deck imports | Pilot C, recommend policy first |
| R4 | [A printed card resolves as a token](#r4) | Card lookup | Queued after B |
| R5 | [Ineligible commander accepted](#r5) | Deck validation | Queued after C |
| R6 | [Commander owner loses destination choices](#r6) | Zones and replacement | Queued |
| R7 | [Controller loses legend choice](#r7) | State-based actions | Queued after R6 in shared file |
| R8 | [Controller loses trigger order](#r8) | Trigger scheduling | Queued after R7 in shared file |
| R9 | [Combat fixes a damage split](#r9) | Combat | Queued |
| R10 | [Cleanup chooses the discard](#r10) | Cleanup | Queued after R9 in shared file |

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

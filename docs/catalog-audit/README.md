# Historical sample of Commander catalog abilities

This is the initial sample, taken before reconciliation. The [full catalog audit](full-audit.md) supersedes the figures below for the current catalog. The CSVs on this page preserve the original observations.

The accelerated extraction is **not interchangeable with the original compiler**. It preserves the ability format, but misses some real effects and adds others that the card cannot perform. This report covers the ability field only. The audit left the catalog unchanged.

## Original catalog

[Sample and per-card review](original-sample.csv) includes 611 distinct cards. The random sample and the older group overlap by seven cards. Use the two membership columns to reproduce the separate totals.

| Comparison | Random sample | Older printing, no listed keywords |
| --- | ---: | ---: |
| Cards | 500 | 118 |
| Same roles, ignoring amounts and other arguments | 407 | 98 |
| Exact ability agreement | 394 (78.8%) | 94 (79.7%) |
| Both returned no tags | 225 | 46 |
| Exact agreement when either side had tags | 169/275 (61.5%) | 48/72 (66.7%) |
| Disagreements favoring original | 31 | 9 |
| Disagreements favoring fast | 42 | 14 |
| Ambiguous or mixed disagreements | 33 | 1 |

I compared the original and fast results against Oracle text for every disagreement, using the repository compiler's goldfish definitions. These are judgments about which output better fits the text. Neither compiler is a reference standard. I also spot-checked the first 50 agreements in the seeded random order. Both methods can miss the same effect, such as Grim Poppet moving −1/−1 counters onto opposing creatures. The percentages measure agreement, not accuracy.

Examples from the older group include Submerge, where the faster pass missed removal by putting a creature on top of a library, and Wheel and Deal, where it attributed opponents' seven cards to the caster, who draws one. The faster pass correctly identified the mana effect on Bubbling Muck and the land destruction on Dust Bowl, both absent in the original catalog.

### Where the fast method gained and lost information

With the batch labels withheld, the custom Python rules matched the original on 381 of 500 cards. Restoring Sparky’s labels changed 27 results. Fifteen became exact matches, two stopped matching and ten still differed. That is a net gain of 13 agreements. One of the two that stopped matching was Eventide’s Shadow, where the draw effect is real and the original missed it.

The Python filters discarded correct codes in some cases. Sparky returned removal for Submerge and board wipe for Worldfire. The assembler dropped both. On Wheel and Deal, it replaced the model’s one-card draw with seven by picking up the opponents’ instruction. The model itself undercounted Time Spiral with a one-card code. These problems require separate fixes.

### Role counts in the random sample

| Role | Original | Fast | Both |
| --- | ---: | ---: | ---: |
| Board_wipe | 7 | 11 | 6 |
| Card_draw | 85 | 85 | 72 |
| Counterspell | 10 | 10 | 10 |
| Enters_tapped | 22 | 20 | 20 |
| Extra_land_drop | 4 | 1 | 1 |
| Haste | 17 | 14 | 14 |
| Landfall_draw | 1 | 0 | 0 |
| Mana_producer | 69 | 75 | 68 |
| Protection | 29 | 14 | 11 |
| Ramp | 8 | 9 | 8 |
| Removal | 34 | 45 | 29 |
| Tutor | 24 | 16 | 15 |

Roles count each card at most once per role. A card can have multiple roles. Equal totals can hide differences. For instance, both methods returned draw on 85 cards, but only 72 of those cards were the same.

## Effect of Sparky on the expansion

[Changes and individual findings](changed-tags.csv) covers all 963 new entries whose ability output changed when the stored Sparky labels were enabled in the accelerated pass. This comparison is against the same accelerated Python rules with those labels withheld. It does not refer to edits to the original 10,010 entries. The earlier run added tags to 874 otherwise untagged cards and changed 89 already tagged cards.

For a second opinion, I ran the repository's standard single-card classifier on all 963 cards without giving it either earlier result. It used the same Inkling 2 Mini model, so the two model outputs can have correlated errors. The standard pass matched the entire accelerated ability field on 472 cards. On 92 more it included all the newly added roles but differed in parameters or other tags. On 399 it omitted at least one added role.

The Oracle review used text checks and targeted reading of Oracle clauses, with extra scrutiny of recipients, quantities, zones and temporary effects. It assesses the **changed effect**, not every other tag on the card. Each card has one primary disposition. This is a triage of the affected group, not an error rate for the entire expansion.

| Finding | Entries | Meaning |
| --- | ---: | --- |
| Supported | 453 | Text supports the role, sometimes conditionally. |
| Proxy | 410 | Indirect, variable or narrower effect, such as a Clue requiring a later payment. Review simulation assumptions before treating these as equivalent. |
| Unsupported | 78 | The role appears wrong for the controller or affected object. This includes 67 removal tags, 10 draw tags and one board wipe. |
| Quantity | 22 | Draw or card access is plausible, but the assigned count conflicts with the effect or confuses a discover limit with a card count. |

Start with the 100 entries marked unsupported or quantity. For example, Hysterical Blindness gives opposing creatures −4/−0 and does not remove them. Unmoored Ego makes the opponent draw. Game Plan draws seven per player. Even exact agreement is imperfect. Both methods labeled Downsize as removal, although −4/−0 does not reduce toughness. The standard pass also missed useful effects such as the mass toughness reduction on Drag to the Bottom, so wholesale replacement would lose information.

## How to interpret the data

- Source snapshot [Scryfall Oracle Cards, 2026-12-16 UTC](https://data.scryfall.io/oracle-cards/oracle-cards-20261216014710.jsonl.gz), SHA-256 `fbb0f7447d0c74cdcbb2b82567754098256a31f02ea9a3c07d499349a3417191`. The source links in the CSVs point to the individual printings. Live Oracle text can change.
- Original catalog from Git commit `26380cb7ce62eb72a52f89184576f04564765744`. The full 10,010-row prefix was unchanged. Expanded catalog SHA-256 `dd2736d0a4812a5e70c4558407e8de86555467e324f3a2076a68a0884eec2c06`.
- For the random sample, sort the 10,010 matching Oracle records by SHA-256 of the UTF-8 string `quadrille-audit-v1:` followed by the Oracle UUID. Take the first 500. The older group includes every original entry with a selected printing before 2003-07-28 and an empty Scryfall keywords list. Printing dates are not first-release dates. Oracle text is updated wording, so this does not test the original printed text or all older designs.
- I reran the same temporary batch scripts used for the expansion on the combined selection. The fast pass routed 489 cards to Sparky in groups of up to 12 with short codes, retrying missing labels in smaller groups. Earthcraft used the standard fallback after those retries. The other 122 used the local extraction rules alone. The temporary batching and regular expressions are separate from the tracked compiler. These CSVs preserve the results for comparison.
- The standard rerun used the repository's process_card function with inkling-2-mini, temperature 0, low reasoning effort, 2,048 maximum completion tokens and up to 16 concurrent requests, retrying timeouts. A second run can differ.
- The original and fast ability lists were sorted and mana choice colors were sorted before comparison. The role comparison keeps each interaction subtype distinct. Empty lists are shown as `()`. CSV columns contain just the ability expressions, without the outer record. In batch_response, a dash denotes no model tag and skipped denotes a deterministic path. Short codes include D for draw, M for mana, R for removal, P for protection, C for counterspell, B for board wipe, F for land fetching, H and L for tutoring, E for additional lands and T for tapped.

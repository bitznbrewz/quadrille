# Playgroup rules audit

A card marked `Full` has a rules definition with no recorded omissions. In the original playgroup audit, commit `d20e107` closed 111 recorded partial definitions. The four lists in [the original pod](../data/playgroup_pod.json) contain 400 entries and 301 different cards. The seven replacement cards and eleven additional budget cards below were outside that set.

The original pod already contained Role Reversal, Untimely Malfunction, Emry, Mishra’s Bauble and Khârn. Their failures required particular targets, payment sources, zone changes or blocking assignments. The coverage count alone cannot detect these interactions.

## What to run

Use a temporary session to exercise the checked-in pod. Stage 0 checks the list, its bracket floor and its estimated bracket. Stage 1 estimates speed with the solitaire simulator. Stage 2 uses four heuristic players in the rules engine. Stage 3 is optional and can use model pilots.

```bash
store=$(mktemp -d)
opam exec --switch=oxcaml -- dune exec quadrille -- refine init \
  --pod-file data/playgroup_pod.json --seat 0 --target-bracket 3 \
  --benchmark-pod data/playgroup_pod.json --store-dir "$store" --id smoke
opam exec --switch=oxcaml -- dune exec quadrille -- refine run smoke \
  --store-dir "$store" --stage 0
opam exec --switch=oxcaml -- dune exec quadrille -- refine run smoke \
  --store-dir "$store" --stage 1 --seed 20261216 -n 10000 -t 8
opam exec --switch=oxcaml -- dune exec quadrille -- refine run smoke \
  --store-dir "$store" --stage 2 --seed 42420 -n 8 --max-turns 24 \
  --concurrency 1 --verify-replays
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim \
  -pod-file data/playgroup_pod.json -seed 79000 -n 4 -max-turns 24 \
  -no-talk -verify-replays -save-replay "$store/first.sexp"
opam exec --switch=oxcaml -- dune exec quadrille -- pod replay "$store/first.sexp" -verify
```

The candidate replaces seat 0 of the benchmark pod. To compare revisions, keep the three opponents, pilot settings, seed ranges and rotation fixed. Each game rotates the decks and their bot personalities together. Running a later seed as game one can change which bot pilots each deck, even if the deck seating matches. Use a different benchmark for a different commander when necessary to avoid duplicating a deck.

The verification flags re-execute **every** game's decisions with engine invariants enabled. A failed game, invariant violation, outcome mismatch or changed event digest fails the batch. The separate `-save-replay` option writes just the first game. Replay uses recorded decisions and makes no model calls. A loop can reproduce exactly, so inspect the loop warnings even after verification succeeds. Preserve the batch seed and run through the reported game number to reproduce its seating.

## Regression scenarios

| Interaction | Behavior under test |
| --- | --- |
| Pendant of Prosperity | Resolve the controller’s land, including a reveal or life payment, before the owner draws. Put entry triggers on the stack after both players finish. |
| Reins of Power, donations and elimination | A change of controller removes attackers and blockers from combat. A creature remains blocked if its last blocker leaves. Expiring control effects restore the previous grant or the original controller. |
| Phasing and elimination | Resolve control changes while a permanent is phased out. If its controller at phase-out leaves, a surviving permanent returns at the first untap after that player's next turn would have begun. Auras and Equipment that phased out with it return with it. |
| Role Reversal, Untimely Malfunction and Forked Bolt | Check each target when resolution starts. Cancel the spell if all announced targets are illegal. Preserve the original damage allocation if only one survives. |
| Clever Concealment and Dawn’s Truce | Phasing has zero or more targets. Promising a gift does not target its recipient. |
| Toxic Deluge, Bitter Triumph and delve | Finish the cost choices before consuming resources. Pay once and record only the mana spent on the spell. |
| Emry and Mishra's Bauble | Leaving the graveyard expires the permission. The Bauble needs a fresh permission if it returns. |
| Khârn the Betrayer | A bot satisfies mandatory combat, including evasion and menace restrictions. Damage replacement finishes before a player dies from simultaneous damage. |
| Oath of Lieges | The player whose upkeep triggered Oath chooses an opponent with more lands. If that player has left, there is no choice and no default target. |
| Minds Aglow | Only surviving seats receive payment prompts. |
| The Great Work | If a player leaves after casting another player's card, remove the borrowed spell from the stack. Surviving players keep their own abilities on the stack. |
| Ancient Tomb and Izzet Boilerworks | Count both mana. Preserve each unspent color. Boilerworks enters tapped and returns a land. |
| Fast lands, reveal lands and Ravnica bounce lands | All ten color pairs in each cycle agree between the built-in solitaire definitions and the raw catalog. The compiler handles both current and older wording. |
| Pilot reports | Show simultaneous elimination as information. Preserve independent warnings for loops, turn limits and stranded cards. Include the game seed once on fallback failure. |

The [Pendant scenarios](../test/rules/pendant_test.ml) exercise 49 pairs of land choices and a player paying their last two life. The [combat tests](../test/rules/control_change_test.ml) and [spell tests](../test/rules/spell_target_test.ml) combine focused examples with deterministic Quickcheck generators and shrinkers. The [other card scenarios](../test/rules/deck_card_test.ml), [solitaire tests](../test/goldfish/quadrille_goldfish_test.ml), [pilot tests](../test/refine/refine_test.ml) and [replay tests](../test/pod/dst_replay_test.ml) also run locally.

## December 16, 2026 deck snapshot

The external deckbuilding audit used five lists and two versions of each. The in-repository pod above is the earlier baseline. Its four-game example exercises the verifier with local data.

| Group | Added rules definitions |
| --- | --- |
| Bracket 3 revisions | Darkslick Shores, Exsanguinate, Indulging Patrician, The Gaffer, Fevered Visions, Gelectrode, Blazing Volley |
| Budget Ghyrson | Aetherize, Spell Pierce, Mana Geyser, Runaway Steam-Kin, Prodigal Pyromancer, Roiling Vortex, Third Path Iconoclast, Desolate Lighthouse, Ferrous Lake, Frostboil Snarl, Izzet Boilerworks |
| Alternate tested for Golbez | Thought Monitor |

The follow-up used the engine and catalog at `ebd96b9` with the original deckbuilding inputs. All ten lists had 100 catalog hits and 100 cards with full rules definitions. The revised pods had 301 unique cards with full definitions for regular Ghyrson and 300 for Budget Ghyrson. All five revised lists estimated Bracket 3 before and after the velocity check. Golbez retained a low-land advisory at 33 lands. Budget Ghyrson's minimum was 1, so its Bracket 3 rating came from the power estimate.

| Revised deck | Original → revised estimate | Commander cast by turn 8 | Mean turn when cast | Matched wins / decisive games |
| --- | ---: | ---: | ---: | ---: |
| Golbez | 4 → 3 | 99.19% | 2.91 | 27 / 157 |
| Liesa | 4 → 3 | 96.81% | 4.52 | 53 / 157 |
| Zedruu | 3 → 3 | 98.83% | 3.91 | 19 / 157 |
| Ghyrson | 3 → 3 | 99.81% | 3.29 | 50 / 158 |
| Budget Ghyrson | 3 → 3 | 99.72% | 3.15 | 45 / 157 |

Each matched comparison changed one candidate against three fixed opponents. The whole-pod runs changed all four lists together. In the revised budget pod, the fixes moved the totals from 60 to 61 wins for Ghyrson, 27 to 28 for Zedruu, 44 to 43 for Liesa and 24 to 23 for Golbez compared with `d00b720`. Five games were draws. In the revised full pod the totals stayed at 56 for Ghyrson, 49 for Liesa, 27 for Zedruu and 25 for Golbez, with three draws.

Seed `79023` is game four of the revised budget batch starting at `79020`. During turn nine, Zedruu donated a blocked attacker between first-strike and regular damage. The attacker and blocker now both survive that combat. Budget Ghyrson wins on turn 11. The earlier engine had Liesa winning on turn 12. For this case, regenerate the replay with the corrected engine and preserve the batch seating.

After correcting phasing, we repeated the full run. All five bracket estimates, the solitaire results and the win and draw totals in every batch matched the reviewed build at `e7c696a`. The phasing tests cover [Comprehensive Rules](https://media.wizards.com/2026/downloads/MagicCompRules%2020261106.txt) 702.26f–g, 702.26n, 800.4a and 800.4c. Two cases show how play changed when different players controlled a creature and its Equipment.

- At seed `79046`, game three of the original full pod batch starting at `79044`, Swiftfoot Boots stay phased out with Ghyrson during the untap step of the player who controls the Boots.
- At seed `42538`, game seven of the Budget Ghyrson comparisons starting at `42532`, Gorgon’s Head stays with Kessig Flamebreather. With either deck revision, Zedruu wins on turn 19 instead of turn 17.

| Check | Seeds and limits | Games |
| --- | --- | ---: |
| Solitaire | 10,000 per list, base 20261216, eight turns | 100,000 |
| Matched heuristic benchmarks | 42420–42579 for each list | 1,600 |
| Whole pods | 79000–79159 for each original and revised pod with each Ghyrson build | 640 |
| Zedruu follow-up | 92500–92979 each for Wedding Ring, Fevered Visions and Trouble in Pairs | 1,440 |

The 3,680 four-player games used a 24-turn limit, seat rotation and no table talk. The matched and Zedruu runs used batches of eight. Whole pods used batches of four. Every replay verified. Of the 54 draws, 21 reached the turn limit and 33 ended with no survivors. No game triggered the loop detector. In the revised full pod at seed 79016, Folio of Fancies made both remaining players draw eight cards. Neither had enough cards left in their library. A separate 48-game check used four concurrent games with table talk enabled, starting at seed 81800 for each revised pod. All 48 replays verified.

Compared with `d00b720`, win totals changed in 7 of 160 whole-pod batches, 6 of 200 matched batches and 11 of 180 Zedruu batches. These counts refer to batches because a change in one game can cancel out a change in another. In the larger Zedruu comparison, Wedding Ring won 95 of 476 decisive games. Fevered Visions and Trouble in Pairs each won 96 of 476. One win separates the three options, giving little reason to change the list on the basis of those results.

Solitaire estimates mana and speed with simplified card abilities and a deterministic pilot. For example, the pilot reveals an eligible land for Frostboil Snarl whenever possible. Interactive play exposes the choice to the player. Use focused rules scenarios to check game semantics. Matching replays establish reproducibility and check invariants, while individual card interactions still need explicit assertions.

## Companion deckbuilding notes

The [primer corrections](playgroup-primer-corrections.patch) record the three edits applied in the separate `mtg-deckbuilding` project. Master of Etherium’s power and toughness count artifacts its controller has on the battlefield, even when the card is in hand or in the graveyard. The Ghyrson primer labels all three Game Changers consistently. The deckbuilding report separates these follow-up results from the original `26380cb` snapshot. The decklists, imports, pods and archived reports are unchanged.

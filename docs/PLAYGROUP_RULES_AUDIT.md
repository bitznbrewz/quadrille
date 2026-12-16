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

The candidate replaces seat 0 of the benchmark pod. To compare revisions, keep the three opponents, pilot settings, seed ranges and rotation fixed. Use a different benchmark for a different commander when necessary to avoid duplicating a deck.

The verification flags re-execute **every** game's decisions with engine invariants enabled. A failed game, invariant violation, outcome mismatch or changed event digest fails the batch. The separate `-save-replay` option writes just the first game. Replay uses recorded decisions and makes no model calls. A loop can reproduce exactly, so inspect the loop warnings even after verification succeeds. Preserve the batch seed and run through the reported game number to reproduce its seating.

## Regression scenarios

| Interaction | Behavior under test |
| --- | --- |
| Role Reversal and Untimely Malfunction | Pick modes and targets before paying. A targeted Treasure may disappear while paying for the spell. Resolution rechecks legality. |
| Toxic Deluge, Bitter Triumph and delve | Finish the cost choices before consuming resources. Pay once and record only the mana spent on the spell. |
| Emry and Mishra's Bauble | Leaving the graveyard expires the permission. The Bauble needs a fresh permission if it returns. |
| Khârn the Betrayer | A bot satisfies mandatory combat, including evasion and menace restrictions. Damage replacement finishes before a player dies from simultaneous damage. |
| Oath of Lieges and Minds Aglow | The correct upkeep player makes the choice. Eliminated seats receive no prompts. |
| The Great Work | If a player leaves after casting another player's card, remove the borrowed spell from the stack. Surviving players keep their own abilities on the stack. |
| Ancient Tomb and Izzet Boilerworks | Count both mana. Preserve each unspent color. Boilerworks enters tapped and returns a land. |
| Darkslick Shores and Frostboil Snarl | Check lands in play and eligible land types in hand. Fetching a land still respects its entry condition. |

The [casting and combat tests](../test/rules/cr_rules_test.ml), [card scenarios](../test/rules/deck_card_test.ml), [solitaire tests](../test/goldfish/quadrille_goldfish_test.ml) and [replay tests](../test/pod/dst_replay_test.ml) run locally. The replay tests include a deliberate divergence in the second game of a batch.

## December 16, 2026 deck snapshot

The external deckbuilding audit used five lists and two versions of each. The in-repository pod above is the earlier baseline. Its four-game example exercises the verifier with local data.

| Group | Added rules definitions |
| --- | --- |
| Bracket 3 revisions | Darkslick Shores, Exsanguinate, Indulging Patrician, The Gaffer, Fevered Visions, Gelectrode, Blazing Volley |
| Budget Ghyrson | Aetherize, Spell Pierce, Mana Geyser, Runaway Steam-Kin, Prodigal Pyromancer, Roiling Vortex, Third Path Iconoclast, Desolate Lighthouse, Ferrous Lake, Frostboil Snarl, Izzet Boilerworks |
| Alternate tested for Golbez | Thought Monitor |

All ten lists had 100 catalog hits and 100 cards with full rules definitions. All five revised lists had a Bracket 3 estimate before and after the velocity check. Golbez retained a low-land advisory at 33 lands. The budget build had no mandatory bracket increase from its cards, so its Bracket 3 rating comes from the power estimate.

| Check | Seeds and limits | Games |
| --- | --- | ---: |
| Solitaire | 10,000 per list, base 20261216, eight turns | 100,000 |
| Matched heuristic benchmarks | 42420–42579 for each list | 1,600 |
| Whole pods | 79000–79159 for each original and revised pod with each Ghyrson build | 640 |
| Zedruu follow-up | 92500–92979 each for Wedding Ring, Fevered Visions and Trouble in Pairs | 1,440 |

The 3,680 four-player games used a 24-turn limit, seat rotation and no table talk. The matched and Zedruu runs used batches of eight. Whole pods used batches of four. Every replay verified. Of the 54 draws, 21 reached the turn limit and 33 ended with no survivors. No game triggered the loop detector. In the revised full pod at seed 79016, Folio of Fancies made both remaining players draw eight cards. Neither had enough cards left in their library. A separate 48-game check used four concurrent games with table talk enabled.

Solitaire estimates mana and speed with simplified card abilities and a deterministic pilot. For example, the pilot reveals an eligible land for Frostboil Snarl whenever possible. Interactive play exposes the choice to the player. Use focused rules scenarios to check game semantics. Matching replays establish reproducibility and check invariants, while individual card interactions still need explicit assertions.

# Full Commander catalog audit

This audit covers the original 10,010 entries and the 22,644 added later. The [catalog](../../catalogs/edh_staples.sexp) keeps its existing order and typed S-expression format. It uses the [December 16, 2026 Oracle Cards snapshot](https://data.scryfall.io/oracle-cards/oracle-cards-20261216014710.jsonl.gz), SHA-256 `fbb0f7447d0c74cdcbb2b82567754098256a31f02ea9a3c07d499349a3417191`. The snapshot has 32,654 distinct Commander-legal front names and Oracle IDs, including 48 sticker sheets with no standalone spell abilities.

## Integration with main

The integrated catalog has 32,654 rows and SHA-256 `2dc2b64209e766645756e4ebd62f5912fa86e661141ad914cd86e62bea72bcce`. All 22 cards added on `main` through `d4838e4` were already in the expansion. The integrated file preserves the audited front costs, including hybrid mana for Burning-Tree Emissary and Giant Solifuge, and keeps one row per name.

Exactly 30 rows differ from the reviewed catalog in `2f19d8d`. Goldfish now checks the existing land count for ten fastlands, checks the hand for ten reveal lands and returns a controlled land for ten bounce lands. Each of those entries matches both `main` and the compiler output from the pinned snapshot. These specific rules supersede the early-turn estimates below. The historical counts, replay archive and sensitivity experiment describe the pre-integration checkpoint.

## December 17 checkpoint

The original compiler finished all 32,654 entries. It used Inkling 2 Mini on Sparky Flare for 31,750 individual cards and its built-in rules for 904. No failed call was kept as a fallback. Every entry then went through a local review against the snapshot. The additional model checks are paused. These counts include the [independent review](#independent-review) and describe the saved catalog, SHA-256 `fe01114a0913ca9d626f4fb888c9b217cebada59c57de4f9377ae9a691d7fe53`.

| Cards | Inputs disagreed on abilities | Abilities changed from previous catalog | Of those, both inputs agreed | Of those, both were blank | Metadata changed | Unique rows changed |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Original 10,010 | 1,239 | 2,711 | 1,976 | 1,005 | 529 | 3,075 |
| Expansion 22,644 | 4,809 | 3,980 | 1,912 | 1,545 | 0 | 3,980 |
| All 32,654 | 6,048 | 6,691 | 3,888 | 2,550 | 529 | 7,055 |

Of the 6,048 disagreements, 3,245 kept the previous abilities, 1,966 used the rerun and 837 used a different combination or correction supported by the text. Of the 529 original cards with metadata corrections, 165 also changed abilities. The expansion retained its metadata because the original compiler would have introduced discrepancies on 1,087 cards. The native OCaml parser now agrees on all 32,654 records.

The snapshot contains 16,181 entries without Scryfall keywords. Of those, 2,361 use a printing dated before July 28, 2003. In that older group, 474 entries changed ability tags, including 163 previously blank in both versions. The date refers to the selected printing, which may be a reprint. The review uses the current Oracle wording supplied by the snapshot. In the original random sample of 500, 126 entries changed abilities. These figures include changes to simulator estimates and do not measure the error rate of either method.

Sparky completed 4,818 additional comparisons covering all 4,809 disputed expansion entries and nine more cases. A follow-up pass has completed 2,454 of 6,838 planned comparisons. A separate check for omissions has covered 3,292 of 14,530 previously blank entries with text, using small groups of up to six cards. Of the 352 entries flagged so far, 61 now have a supported role and 291 remain blank after review. The first pilot detected six of 11 known roles. The revised prompt detected ten on those same cards, missing the scope of Noetic Scales. It has detected all three held-out controls seen so far. These checks use the same model as the compiler and provide no independent accuracy guarantee.

## Independent review

Gemini 4 Neon at high effort reviewed the uncommitted checkpoint with SHA-256 `1c63461038e89e88637e30ebbd7b4fc21391978536ba7abfe83335657b6fe2bb`. It confirmed the original counts and all 38 recorded corrections. Its review used scans and targeted examples. It did not independently read every card.

Local follow-up changed nine rows. Imprisoned in the Moon and Minimus Containment give the enchanted permanent a mana ability. Counting that as the caster's mana was misleading. Moonsnare Prototype can send a nonland permanent to its owner's library through Channel. Nettlevine Blight makes the enchanted permanent's controller sacrifice it. Both now count as removal. Midgar, Lindblum, Ishgard, Jidoor and Zanarkand have land fronts with no mana cost. Both parsers had copied the Adventure cost. All five already had other metadata changes, so the number of distinct metadata corrections stayed at 529.

The compiler now sends complex short lands such as Lotus Field and Dust Bowl for classification. A single tap line no longer hides other abilities. The checks distinguish front-face mana and haste, reject invalid compound mana symbols and detect bare `Haste` and multi-type lands in the catalog. Among the 50 modal cards with a nonland front and land back, Tangled Florahedron and Drowner of Truth have independent front-side mana evidence. A blanket ban on mana for these cards would miss both.

**Timing assumption.** Goldfish uses an opening multiplayer board to estimate conditional tapped entry. Checklands, slowlands and battlelands begin tapped in that estimate. Fastlands, multiplayer bond lands and shocklands with life paid begin untapped. The simulator cannot reevaluate those conditions later. In 300 Zedruu games with `Hold_interaction` and base seed 42, undoing the changed conditional land flags alone moved turn-five commander presence from 142 to 151 games at the reviewed checkpoint. The earlier fast catalog had 172. Removing the erroneous mana from Imprisoned in the Moon then moved the checkpoint result from 142 to 140. These are sensitivity checks for one deck.

**Open modeling questions.** A permanent with a conditional or one-use resource can still appear reusable. Temple of the False God needs five lands, Tablet of Compleation needs oil counters and Blazing Firesinger requires a separate cast of a prepared spell. Pendant of Prosperity's owner really can draw and put down a land, but an opponent controls the activation. Its estimate assumes cooperation. Keep these cases visible when deciding how to represent conditional resources. The current interaction convention also counts self-protection, omits ability loss or control change alone from removal and generally excludes cycling and transmute from resources on the cast card. Changing those conventions would affect both deck summaries and [rules fallbacks](../rules-audit/findings.md#r3).

## What the review checks

The comparison starts from the original catalog in commit `26380cb7ce62eb72a52f89184576f04564765744` and the accelerated expansion. The same commit's original compiler supplies a separate classification for each group using its built-in paths and Inkling 2 Mini on Sparky Flare. The original compiler is frozen for comparison so later fixes in this worktree cannot affect that baseline.

Each row is matched by Oracle ID and front name. The metadata check compares the compiled record to the native OCaml `Card_metadata.of_scryfall_json` parser. The ability comparison ignores order within a list of tags or color choices. It keeps distinct amounts, search destinations, land restrictions, and the difference between a choice of colors and simultaneous outputs.

The review also scans the entire snapshot for relevant effects, including cards where both versions give the same answer or no tags. It checks recipients, payment versus production, affected zones, the size of the affected group, and the amount granted. A separate model check compares proposed tags with Oracle text. The decision can retain either classification, combine independent effects, or use a correction supported by the text. Agreement measures consistency. It cannot establish an accuracy percentage.

Matching repeated rules text provided another check. Solar Blaze and Wave of Reckoning both make each creature deal damage to itself equal to its power. Both now have the board-wipe role. Kiku's Shadow and Justice Strike apply the same instruction to one target and have removal. Identical text can legitimately give different results when the type line changes. Cyclops of Eternal Fury benefits from its own grant of haste to creatures. Fervor, an enchantment, does not.

Both versions also credited Plaza of Heroes with removal. The words “exile this land” appear before the colon in the activated ability. They pay for hexproof and indestructible on a legendary creature. The audited entry keeps mana and protection. Underdark Rift has a similar cost, but its effect actually puts an opposing permanent into a library, so it retains removal.

## Interpreting the tags

The goldfish simulator has a small set of roles. The tags do not implement full Magic rules in `Cr_engine`. Conditions, probabilities and timing often need approximations. A card with no modeled ability can have substantial rules text.

- **Mana.** The simulator adds every mana tag on a permanent. Simic Growth Chamber supplies green and blue together. A Talisman supplies one mana with color choices, and a Signet supplies one net mana after its activation cost. The choice representation cannot also preserve the Talisman's separate colorless option. Shimmering Grotto supplies one colorless because its color filter consumes as much mana as it produces. For multipliers, count the extra mana from one qualifying source tapped for one. Mana Reflection adds one, and Nyxbloom Ancient adds two. Energy, tickets, cost reductions and payments alone supply no mana. Timing, spending restrictions and consumable tokens are approximate.
- **Cards and lands.** Count cards the controller can acquire. Wheel and Deal gives its caster one card. Its opponents’ seven do not count. Discover gives access to at most one card. Selection, playable exile, Clues and similar sources can use draw as a proxy. Landfall uses its own trigger. A search that puts an extra land into play counts once as ramp. A fetchland models the resulting mana source. A tutor can stand in for a restricted search, but the available types and destinations are coarse.
- **Interaction.** Look for actual effects on opposing permanents, including damage, toughness loss, forced sacrifice, bouncing and putting objects into libraries. Grim Poppet can move negative counters to another creature. Downsize reduces power alone. A limited set of targets counts as removal and a whole eligible class counts as a board wipe. Cyclonic Rift has both roles through overload. A responsive blink or return to hand can protect a friendly permanent. Broad limits on attacks can also count as protection.
- **Modes and faces.** Normal casting uses the front card's metadata. A separately played land face cannot supply mana when the spell is cast. For mutually exclusive resource modes of a single spell or trigger, the catalog uses one representative outcome. Separate activations, recurring triggers and transformations can still supply more than one role.
- **Loyalty.** For planeswalkers the review prioritizes abilities available at starting loyalty. For example, Chandra, Fire Artisan can immediately provide one playable card with her +1. Giving her seven cards would assume the −7 was already available. Other planeswalkers can have both mana and draw abilities on separate activations. The simulator can credit those resources on the same turn because it does not model loyalty costs or activation timing.

The simulator counts a land once before considering the permanent that modifies it. Abundant Growth changes the available colors and draws a card. Gift of Paradise lets a land tap for two mana, so the estimate adds one. By contrast, a token created by Awaken the Woods has the Forest type and can itself tap for green. The estimate assumes one such token, even though X and summoning sickness affect the real output. Effects such as Jaheira, Friend of the Forest and Cryptolith Rite similarly assume one eligible nonland object that gains a mana ability.

Interaction tags can describe an alternative use from hand. Boseiju, Who Endures taps for mana when played as a land. Channel gives it a separate removal role by discarding it instead. The two uses cannot occur together. The simulator does not attempt to resolve the card's Channel ability.

Several effects are easy to miss in a search for a single keyword. Stench of Decay reduces the toughness of nonartifact creatures without saying “all” or “each.” Crackle with Power can damage several chosen targets. Six can put a land from the cards just milled into hand without drawing or searching. Watcher for Tomorrow gives its owner access to the hidden card when the creature leaves play. The regression tests check these cases alongside power-only debuffs, self-bounce and graveyard exile.

The interaction roles describe what a card can do under its conditions. They do not guarantee a useful target or a successful removal. Flanking can kill a one-toughness blocker before combat damage. Annihilator forces sacrifice on attack. Bloodroot Apothecary and Vengeful Tracker only react to an opponent's sacrifice and lose the removal tag. The Tabernacle at Pendrell Vale illustrates the limit of the board-wipe role. It can remove a whole class of permanents, but each creature has a separate upkeep trigger and its controller can pay to keep it.

Several judgments affect how the results should be used.

- **Recovery and protection.** A spell like Feign Death can give a specific creature a way back before a removal spell resolves. An ability like earthbend can do this for a land. Both count as protection, even though a death still happens. A card that can only bring itself back from the graveyard, such as Reassembling Skeleton, has no such role. Eldrazi Displacer can blink a creature in response to removal. Soulherder's scheduled end-step blink has different timing.
- **Zones and timing.** Exile until a later step can temporarily remove an opposing threat. Immediate blink, exiling a graveyard or replacing a trip to the graveyard does not qualify. Time Stop and Mandate of Peace can exile opposing spells from the stack. Golden Guardian can fight only another creature its controller controls. Vampire Hexmage can remove the last loyalty counter from an opposing planeswalker, sending it to the graveyard as a [state-based action](../../lib/rules_engine/cr_engine_zones.ml).
- **Land estimates.** Deep Space 9 can put all permanent cards from the top four cards of the library directly into play. Lands qualify, so the estimate is one land on a successful reveal. The simulator cannot choose which cards appear. Repeated placement of a permanent from hand, as with Kona, Rescue Beastie, can use one extra land drop as a proxy. A one-time placement from hand does not grant a recurring allowance.

Twisted Reflection illustrates why the whole card matters. Its first mode gives a creature −6/−0. Entwine lets the caster also switch the same creature's power and toughness. The [layer order](../../lib/rules_engine/cr_layers.ml) applies the modification before the switch, so a 4/4 can end up as a 4/−2. The card keeps removal. Downsize only reduces power and loses that tag.

## Reviewed cases

[The 38 reported errors](confirmed-38.csv) include 28 unsupported mana tags, five removals, one board wipe and four draw effects. Nine of the same invalid roles were present in the working expansion. The remaining 29 appeared only in the original compiler's rerun. All 38 lose the unsupported role. Eight have independently supported interaction and 30 have no modeled ability. Halls of Mist is one of the eight. Its cumulative upkeep consumes mana and its attack restriction can protect the player. These cases overlap the [historical audit](README.md), so their counts should not be added together.

[The 16 reviewed large outputs](reviewed-extremes.csv) include 13 quantities stated in the text, sometimes behind a condition. Three are estimates. Ancient Silver Dragon uses 10 for a d20 roll with a mean of 10.5. Peer into the Abyss assumes the caster targets themselves. Its half-library draw and Enter the Infinite's whole-library draw use 20 as the estimate. The simulator does not track the probability of achieving a conditional value such as Fiery Gambit's nine cards.

## Repeatable checks

With the matching bulk file at `data/oracle-cards.jsonl.gz`, run from the repository root.

```bash
python3 tools/audit_catalog.py catalogs/edh_staples.sexp --complete \
  --scryfall data/oracle-cards.jsonl.gz --pod data/playgroup_pod.json \
  --reviewed-extremes docs/catalog-audit/reviewed-extremes.csv
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish validate-catalog \
  catalogs/edh_staples.sexp --pod-file data/playgroup_pod.json
./scripts/verify.sh --fmt-changed
```

The Python check requires every legal card exactly once with the expected metadata and checks known semantic invariants. The native loader validates the typed catalog. Neither command re-runs the model or decides every ambiguous case. Omitting `--reviewed-extremes` surfaces all draws above seven and total mana outputs above five for review. With the file, only an exact match on Oracle ID, Oracle text hash and output is accepted. A changed or obsolete review fails the complete check. Subset audits check stale reviews only for IDs in the subset.

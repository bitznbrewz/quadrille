The same legal import must be refused before serving and remain replayable in sim.

  $ printf 'Commander: Prosper, Tome-Bound\nDeck:\n96 Swamp\n1 Abrade\n1 Phyrexian Obliterator\n1 Scrap Mastery\n' > import.txt
  $ pod() { ../../bin/main.exe pod "$@" -deck-file import.txt -catalog ../../catalogs/edh_staples.sexp -pod-file ../../data/playgroup_pod.json; }
  $ pod serve >serve.out
  Cannot serve. Unsupported rules cards (3): Phyrexian Obliterator, Prosper, Tome-Bound, Scrap Mastery
  [1]
  $ pod sim -n 1 -max-turns 1 -seed 42 -verify-replays >sim.out
  Warning: approximate rules fallback for Phyrexian Obliterator, Prosper, Tome-Bound, Scrap Mastery
  $ grep 'Verified 1 deterministic' sim.out
  Verified 1 deterministic replays with invariants.

A Rule 0 wishboard requires an explicit opt-in, including in the Myra example.

  $ cp ../../decks/examples/circus_of_value.txt import.txt
  $ pod sim -n 1 -max-turns 1 -seed 42 -verify-replays >blocked.out
  Failed to load pod: Rules imports do not support a sideboard, maybeboard or outside-game companion
  [1]
  $ pod sim -allow-wishboard -n 1 -no-talk -seed 29165419 -max-turns 18 -verify-replays >circus.out
  $ grep 'Verified 1 deterministic' circus.out
  Verified 1 deterministic replays with invariants.

The same legal import must be refused before serving and remain replayable in sim.

  $ printf 'Commander: Prosper, Tome-Bound\nDeck:\n96 Swamp\n1 Abrade\n1 Phyrexian Obliterator\n1 Scrap Mastery\n' > import.txt
  $ pod() { ../../bin/main.exe pod "$@" -deck-file import.txt -catalog ../../catalogs/edh_staples.sexp -pod-file ../../data/playgroup_pod.json; }
  $ pod serve >serve.out
  Cannot serve. Unsupported rules cards (4): Abrade, Phyrexian Obliterator, Prosper, Tome-Bound, Scrap Mastery
  [1]
  $ pod sim -n 1 -max-turns 1 -seed 42 -verify-replays >sim.out
  Warning: approximate rules fallback for Abrade, Phyrexian Obliterator, Prosper, Tome-Bound, Scrap Mastery
  $ grep 'Verified 1 deterministic' sim.out
  Verified 1 deterministic replays with invariants.

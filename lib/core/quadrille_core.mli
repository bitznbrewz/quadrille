(** [quadrille.core] — Shared canonical domain library for Quadrille.

    Provides unified, typed representations with [sexp], [bin_io], [yojson],
    [compare], and [equal] across all Quadrille subsystems
    ([quadrille.goldfish], [quadrille.rules], [quadrille.protocol], and
    [quadrille.pod]):

    - {!Color} & {!Color_identity}: WUBRG color model and Commander identity ops
    - {!Mana} & {!Mana_cost}: Full MTG mana cost parser (generic, colored, [{C}],
      [{S}], [{X}], hybrid, twobrid, colorless-hybrid, Phyrexian) and an exact
      min-cost bipartite pip solver
    - {!Card_metadata}: Canonical card metadata with type-line parsing,
      MDFC / Split / Adventure / Transform face support, Scryfall JSON, and pod JSON
    - {!Decklist}: Unified plain-text (Moxfield / Archidekt / MTGO / inline spec)
      and multi-seat pod JSON ([data/playgroup_pod.json]) loader
    - {!Catalog}: Fast O(1)-indexed 6,000+ card catalog loader, structured trait
      extraction, deterministic oracle-text fallback, and coverage auditor
    - {!Bracket}: Codified WotC Commander Brackets (1-5) rules, official
      59-card Game Changers list (5 categories), Permanent Fast Mana caps,
      MLD/extra-turn/2-card-combo detection, and heuristic deck bracket
      classifier *)

module Color = Color
module Color_identity = Color_identity
module Mana = Mana
module Mana_cost = Mana.Cost
module Card_metadata = Card_metadata
module Decklist = Decklist
module Rules_view = Rules_view
module Catalog = Catalog
module Bracket = Bracket

<p align="center">
  <img src="assets/icon.svg" alt="Quadrille icon" width="84" height="84" />
</p>

<h1 align="center">Quadrille</h1>

<p align="center">
  <strong>Four-seat card-table politics meets deterministic OCaml simulation.</strong>
</p>

**Quadrille** is an OCaml 5 monorepo (built in Jane Street's `Core` / `Async` / `ppx_expect` style) uniting three tightly connected Commander (EDH) simulation systems:

1. **Monte Carlo Goldfish Simulator (`quadrille.goldfish`)** — Fast multi-domain OCaml 5 goldfishing with London mulligans, mana-curve & combo-assembly analytics, pluggable strategies, and a 32,654-entry Commander catalog (`catalogs/edh_staples.sexp`).
2. **Authoritative OCaml Rules Engine (`quadrille.rules`)** — Typed `Engine_intf.S` boundary, deterministic RNG (`Splittable_random`), Commander legality validation, Comprehensive Rules lookup (`Rules_lookup`), and `Cr_engine` (the full OCaml Comprehensive Rules kernel with layers, replacement effects, stack, triggers, and SBAs).
3. **Fourtop 4-Player Pod Simulator (`quadrille.pod` & `quadrille.protocol`)** — Multi-agent Commander playtester where four isolated AI seats pilot real decks over `Async_rpc` (`Bin_prot`) or NDJSON, see only legal hidden-information views (`Seat_view.t`), negotiate non-binding deals through turn-structured table talk (`Social_ledger`), and run faster than real time against local LLM endpoints (e.g., NVIDIA Flare / `llama.cpp`) or heuristic bots.

---

## Quick Start

Requires OCaml `>= 5.2` (tested on `oxcaml` / OCaml `5.4.0+ox`), Dune `>= 3.20`, and Jane Street's `core`, `async`, `async_rpc_kernel`, `splittable_random`, `ppx_jane`, `yojson`, and `expect_test_helpers_core`.

```bash
# Build all libraries and the unified CLI
opam exec --switch=oxcaml -- dune build

# Run both pod and goldfish ppx_expect suites
opam exec --switch=oxcaml -- dune runtest

# Inspect CLI help
opam exec --switch=oxcaml -- dune exec quadrille -- --help
```

### Fourtop 4-Player Pod Simulator (`quadrille pod`)

```bash
# Run 20 fast heuristic 4-player games with seat rotation
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim -n 20 -concurrency 4

# Run a live 4-player Commander game with local LLM pilots (e.g., Sparky Flare)
# Defaults: strict json_schema mode, -thinking-t1 48, -thinking-t2 128 (pass -use-json-object to opt out)
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim \
  -n 1 -seed 2026 -max-turns 14 \
  -pod-file data/playgroup_pod.json \
  -spark-host 192.168.1.179 -spark-port 8000 -model inkling-2-mini \
  -live -save-replay game.replay.sexp

# Run 4 concurrent pods in parallel against Sparky Flare (max_concurrency: 16)
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim \
  -n 4 -concurrency 4 -seed 2026 -max-turns 14 \
  -pod-file data/playgroup_pod.json \
  -spark-host 192.168.1.179 -spark-port 8000 -model inkling-2-mini

# Replay a saved deterministic Sexp event log (with hidden draws & private bluff plans revealed)
opam exec --switch=oxcaml -- dune exec quadrille -- pod replay game.replay.sexp -reveal-private

# Start the authoritative Async_rpc + NDJSON match server and connect isolated seat agents
opam exec --switch=oxcaml -- dune exec quadrille -- pod serve -rpc-port 9000 -json-port 9001
opam exec --switch=oxcaml -- dune exec quadrille -- pod agent -host 127.0.0.1 -port 9000 -seat 0 -persona politician
```

### Monte Carlo Goldfish Simulator (`quadrille goldfish`)

```bash
# Inspect and validate a 100-card Commander decklist
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish inspect decks/aesi_simic_ramp.txt

# Simulate 2,000 seeded games across 4 OCaml 5 domains
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish simulate decks/aesi_simic_ramp.txt \
  -n 2000 -t 8 -s ramp-first --domains 4 \
  --goal commander --goal mana:6 --goal lands:5

# Track combo assembly with the compiled Commander catalog
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish simulate decks/prosper_rakdos_treasure.txt \
  --catalog catalogs/edh_staples.sexp -n 5000 -t 10 --domains 8 \
  --goal commander --goal mana:6

# Compare two strategies or decks head-to-head on identical seeds
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish compare decks/aesi_simic_ramp.txt \
  --strategy-a greedy-curve --strategy-b hold-interaction -n 2000 -t 8

# Inspect, simulate, or audit decks directly from data/playgroup_pod.json
# (loads catalogs/edh_staples.sexp automatically when present; pass --no-catalog to disable)
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish inspect \
  --pod-file data/playgroup_pod.json --commander Zedruu
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish simulate \
  --pod-file data/playgroup_pod.json --seat 2 -n 1000 -t 8 --domains 4
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish audit-pod \
  data/playgroup_pod.json --catalog catalogs/edh_staples.sexp --simulate -n 500
```

#### Commander catalog coverage

The catalog indexes all 32,654 Commander-legal names in the [Scryfall Oracle Cards snapshot](https://data.scryfall.io/oracle-cards/oracle-cards-20261216014710.jsonl.gz) from December 16, 2026 UTC. This includes 70 entries without an EDHREC rank. The 48 sticker sheets have no spell type or abilities. Multi-face cards use the front name for lookup.

The [full catalog audit](docs/catalog-audit/full-audit.md) describes the corrections, the evidence for large outputs and the limits of the ability tags. To check the complete snapshot and the four pod decks offline, run

```bash
python3 tools/audit_catalog.py catalogs/edh_staples.sexp --complete \
  --scryfall data/oracle-cards.jsonl.gz --pod data/playgroup_pod.json \
  --reviewed-extremes docs/catalog-audit/reviewed-extremes.csv
```

The catalog supplies metadata and approximate goldfish ability tags. The [Commander rules audit handoff](docs/rules-audit/README.md) explains how to check what `Cr_engine` actually does with a card. To append new cards from a later Oracle Cards dump with Sparky, then validate the catalog locally, run

```bash
python3 tools/compile_catalog.py --scryfall-bulk data/oracle-cards.jsonl.gz \
  --limit 0 --resume --out catalogs/edh_staples.sexp
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish validate-catalog \
  catalogs/edh_staples.sexp --pod-file data/playgroup_pod.json
```

If classification fails, the compiler exits with an error and omits the affected rows. Repeat the same command with `--resume` to retry missing names. Existing names are skipped even if Oracle text has changed.

### Commander Brackets Classifier (`quadrille bracket`)

Codifies Wizards of the Coast's Commander Brackets (1–5) rules and official 59-card Game Changers list (December 14, 2026) across 5 categories with Permanent Fast Mana caps, Mass Land Denial, Extra-Turn chaining, and 2-card infinite combo detection plus curve/staple heuristics and optional Monte Carlo goldfish velocity tie-in (`--simulate`).

```bash
# Classify a plain-text decklist with optional Monte Carlo goldfish velocity
opam exec --switch=oxcaml -- dune exec quadrille -- bracket check decks/prosper_rakdos_treasure.txt --simulate

# Rank and balance-check every seat in a 4-deck pod JSON
opam exec --switch=oxcaml -- dune exec quadrille -- bracket pod data/playgroup_pod.json --simulate

# Print the codified Commander Brackets rules and official Game Changers list
opam exec --switch=oxcaml -- dune exec quadrille -- bracket rules
```

### Quadrille Table (`quadrille table`)

A browser-based, manual-first virtual tabletop for 2–6 players with turn structure, priority tracking, stack resolution, hidden-information isolation, deck import, and disk persistence. Friends join by opening a room link in any modern browser — no installation required.

```bash
# 1. Build the browser frontend (once, or after web/ changes)
cd web && npm install && npm run build && cd ..

# 2. Start the local Quadrille Table server (optional Sparky Flare flags for AI bots)
opam exec --switch=oxcaml -- dune exec quadrille -- table serve -port 8080 -spark-host 192.168.1.179 -spark-port 8000 -model inkling-2-mini
```

Open `http://localhost:8080/` in your browser, pick a room code, and share the link. Room state and the Scryfall card cache are stored outside the repository under `~/.local/share/quadrille-table` by default (override with `-data-dir`).

**Fourtop AI Bot Seats:** Click **+ Add Bot** on any open seat in the lobby or at the table to seat an in-process OCaml bot over an in-memory `Async.Pipe` (sharing the exact same `View.for_viewer` hidden-information firewall as human players). Choose any preset deck (`data/playgroup_pod.json`, `decks/*.txt`, or built-in samples) or paste any Moxfield/plain-text decklist, pick a persona (`Politician`, `Archenemy`, `Timmy`, or `Control`), and select **Sparky LLM** (`inkling-2-mini` + `Social_ledger` table talk with automatic fast **Heuristic** fallback if Sparky is asleep) or **Fast Heuristic**. Pause/Resume or Undo anytime to fix triggers or take over a seat.

**Exposing to remote players via a tunnel:** Run the server locally on port `8080` and publish it through a tunnel (neither tool is installed or configured automatically):

- **Tailscale Funnel:** `tailscale funnel 8080` — gives you an HTTPS URL (`https://<machine>.<tailnet>.ts.net`) that forwards HTTP and WebSockets directly to `localhost:8080`.
- **Cloudflare Tunnel:** `cloudflared tunnel --url http://localhost:8080` — creates a temporary `https://*.trycloudflare.com` URL supporting WebSockets.

Share the resulting `https://.../?room=<your-room>` link with your playgroup.

---

## Repository Layout

| Path | Library / Purpose |
| :--- | :--- |
| `bin/` | Unified `quadrille` CLI (`main.ml`, `pod_cli.ml`, `goldfish_cli.ml`, `bracket_cli.ml`, `table_cli.ml`) |
| `lib/core/` | `quadrille.core` — Shared canonical `Color`, `Color_identity`, `Mana` / `Mana_cost` parser & exact bipartite pip solver, `Card_metadata` (MDFC/split/adventure/transform), unified `Decklist` (`.txt` & pod JSON), `Catalog` + auditor, and Commander `Bracket` classifier |
| `lib/protocol/` | `quadrille.protocol` — Seats, IDs, phases, cards, legal actions, hidden-info `Seat_view.t`, `Table_talk` + `Social_ledger`, deterministic `Event.t`, and `Rpc_protocol` |
| `lib/rules_engine/` | `quadrille.rules` — `Engine_intf.S`, `Cr_engine` (Comprehensive Rules kernel), `Cr_card_dsl`, `Cr_layers`, `Cr_mana`, `Cr_replacement`, `Deck`, `Sample_decks`, and `Rules_lookup` |
| `lib/pod/` | `quadrille.pod` — Functorized `Match_runner.Make`, `Rpc_server`, `Seat_agent`, `Openai_agent` (Sparky Flare / `llama.cpp` telemetry & JSON salvage), and `Heuristic_agent` |
| `lib/goldfish/` | `quadrille.goldfish` — `Mana`, `Card`, `Card_db`, `Deck`, `Game_state`, `Strategy`, `Stats`, and multi-domain `Simulator` |
| `lib/table/` | `quadrille.table` — Pure immutable tabletop core (`State`, `View`, `History`, `Rng`, turn/priority skeleton, hidden-info firewall) |
| `lib/table_server/` | `quadrille.table_server` — `cohttp-async` + `cohttp_async_websocket` server, room persistence, seat tokens, Scryfall bulk deck importer, and in-process Fourtop AI bots (`Bot_macros`, `Bot_decks`, `Bot_bridge`, `Bot_seat`) |
| `web/` | TypeScript / React / Vite browser frontend for Quadrille Table (builds to gitignored `web/dist/`) |
| `test/core/` | `ppx_expect` suite for `quadrille.core` mana parsing, exact bipartite solver property/differential tests, multi-face metadata, decklists, and catalog auditing |
| `test/pod/` | `ppx_expect` suite for protocol, hidden-info invariants, RPC round-trip, and LLM request shaping |
| `test/goldfish/` | `ppx_expect` suite for mana solver, deck validation, London mulligans, strategies, and domain parity |
| `catalogs/` | Precompiled Commander S-expression catalog (`edh_staples.sexp`) |
| `decks/` | Sample legal 100-card Commander decklists (`aesi_simic_ramp.txt`, `prosper_rakdos_treasure.txt`) |
| `data/` | Exported 4-deck Bracket 3 playgroup pod (`playgroup_pod.json`); place local Scryfall `oracle-cards.jsonl.gz` here (gitignored) |
| `tools/` | Offline Scryfall/catalog scripts (`export_playgroup_pod.py`, `compile_catalog.py`, `audit_catalog.py`) |
| `docs/` | Architecture & concept doc (`CONCEPT-multi-agent-mtg.md`) and Spark hardware guides |

---

## Architecture Boundaries (For Parallel Work)

The repository is intentionally split along module boundaries so multiple contributors or agents can work in parallel worktrees with minimal merge conflicts:

- **`lib/core/`** owns shared canonical domain types (`Color`, `Color_identity`, `Mana` parser & exact bipartite pip solver, `Card_metadata`, `Decklist`, and the `Catalog` bridge).
- **`lib/rules_engine/`** owns MTG rules execution behind `Engine_intf.S` (the OCaml Comprehensive Rules kernel, layer evaluator, stack/triggers, mana solver, and card effect DSL).
- **`lib/pod/` & `lib/protocol/`** own table orchestration, `Async_rpc` / NDJSON networking, hidden-information projection, table talk / `Social_ledger`, prompt engineering, and Sparky/LLM batching.
- **`lib/goldfish/`** owns high-throughput single-player Monte Carlo goldfishing and statistical reporting.

---

## Fan Content Notice

Quadrille Table is unofficial Fan Content permitted under the Fan Content Policy. Not approved/endorsed by Wizards. Portions of the materials used are property of Wizards of the Coast. ©Wizards of the Coast LLC.

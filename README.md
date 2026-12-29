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

# Replay every game with invariants and compare the recorded events and outcomes
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim \
  -pod-file data/playgroup_pod.json -seed 79000 -n 4 -max-turns 24 -no-talk -verify-replays

# Seat the Jenny Flint and Madame Vastra example in a local playgroup game
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim \
  -pod-file data/playgroup_pod.json -deck-file decks/examples/lesbian_mukbang.txt \
  -catalog catalogs/edh_staples.sexp -seed 3000 -n 1 -no-talk -verify-replays

# Run four local games with the five-color Codie example and verify every replay
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim \
  -pod-file data/playgroup_pod.json -deck-file decks/examples/codie_ravenous_codex.txt \
  -catalog catalogs/edh_staples.sexp -seed 29117778 -n 4 -max-turns 24 -no-talk -verify-replays

# Play Myra with the optional Rule 0 wishboard
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim -allow-wishboard \
  -pod-file data/playgroup_pod.json -deck-file decks/examples/circus_of_value.txt \
  -catalog catalogs/edh_staples.sexp -seed 29165419 -n 4 -max-turns 24 -no-talk -verify-replays

# Check the four guild decks against live Scryfall, then run the exported pod offline
python3 tools/verify_guild_decks.py --write-pod /tmp/quadrille-guilds.json
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim \
  -pod-file /tmp/quadrille-guilds.json -n 4 -max-turns 50 -verify-replays

# Run a live 4-player Commander game with local TensorFold LLM pilots
# Defaults: strict json_schema mode, reasoning_effort "none" (T1) / "low" (T2) (pass -use-json-object to opt out)
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim \
  -n 1 -seed 2026 -max-turns 14 \
  -pod-file data/playgroup_pod.json \
  -spark-host 127.0.0.1 -spark-port 18655 -model NemoChonk-Nano-95B-A7B-Preview \
  -live -save-replay game.replay.sexp

# Run 4 concurrent pods in parallel against TensorFold
opam exec --switch=oxcaml -- dune exec quadrille -- pod sim \
  -n 4 -concurrency 4 -seed 2026 -max-turns 14 \
  -pod-file data/playgroup_pod.json \
  -spark-host 127.0.0.1 -spark-port 18655 -model NemoChonk-Nano-95B-A7B-Preview

# Replay a saved deterministic Sexp event log (with hidden draws & private bluff plans revealed)
opam exec --switch=oxcaml -- dune exec quadrille -- pod replay game.replay.sexp -reveal-private

# Start the authoritative Async_rpc + NDJSON match server and connect isolated seat agents
opam exec --switch=oxcaml -- dune exec quadrille -- pod serve -pod-file data/playgroup_pod.json -rpc-port 9000 -json-port 9001
opam exec --switch=oxcaml -- dune exec quadrille -- pod agent -host 127.0.0.1 -port 9000 -seat 0 -persona politician
```

New rules-enforced games and `pod serve` require a built-in or validated definition for every card. The synthetic sample pod includes approximations, so use the playgroup file above for strict play. The lobby lets you compile missing cards before starting. `pod sim` and Refine report the names of cards that use approximate rules.

Compiled card overlays require `schema_version = 9`. Recompile overlays from version 8 or earlier. If the server reports an incompatible `cr_dsl_overlay.sexp`, move that cache aside before restarting, then recompile the affected cards in the lobby. Replays and saved sessions without embedded overlays use the same file format. Changes to decision options or event descriptions can still affect verification of older replays.

The three lists in [decks/examples](decks/examples/) are available through **Import Custom Deck…** and the CLI. The lobby and random bot pool skip this directory.

The [Jenny Flint and Madame Vastra example](decks/examples/lesbian_mukbang.txt) has two commanders and 98 mainboard cards. Put both names on separate lines in the Commander section. Pod JSON uses one `commander` object and an optional `partner` object. Include each commander's front-face `subtypes` for Background and Doctor's companion pairs. The rules engine combines color identities and tracks each physical commander's casts and combat damage separately. Binary seat clients need `commander.join_seat` version 6.

The [Codie, Ravenous Codex example](decks/examples/codie_ravenous_codex.txt) has one commander and 99 mainboard cards. In Rules-Enforced mode, a `PREPARED` badge shows that a creature has a spell ready. Hover over the creature to see the spell name. When `CAST` appears, select the creature to cast the spell or choose between casting and activating its other abilities. The creature stays on the battlefield. Only the spell goes on the stack.

The [Myra the Magnificent example](decks/examples/circus_of_value.txt) includes a separate 22-card Attraction deck and a 23-card Rule 0 wishboard. In Rules-Enforced mode, include a Wish in the starting deck to enable the `Sideboard:` or `Wishboard:` section. Both `pod sim` and `pod serve` reject sideboards by default. Use `-allow-wishboard` to opt in. The [rules notes](docs/circus-of-value.md) cover the visit roll, private choices and the two cards with unsupported sticker placement.

The **Clash pod** adds four 100-card presets with built-in rules for every card. In a Rules-Enforced room, open **Your Deck → More preset decks**, pick a commander and wait for the other seats before choosing **Start Rules Game**. Each list also works with **Import Custom Deck…**. Keep the `Commander:` section.

- [Ulalek, Fused Atrocity](decks/ulalek_fused_atrocity.txt) — Cast Eldrazi and keep two colorless mana for a copy. Order a cast trigger below Ulalek if you want to copy it. To sacrifice a Spawn or Scion for mana before a spell resolves, switch to **Full Control** and confirm the token’s mana ability.
- [Zhulodok, Void Gorger](decks/zhulodok_void_gorger.txt) — Cast a colorless spell of mana value seven or more from hand. Decide whether to cast each cascade hit separately.
- [Silverquill, the Disputant](decks/silverquill_the_disputant.txt) — Sacrifice a creature with at least one power to copy an instant or sorcery. Confirm with no selection to decline.
- [Slimefoot, the Stowaway](decks/slimefoot_the_stowaway.txt) — Grow Saprolings and sacrifice them to damage each opponent. Leave priority stops on to activate abilities during other turns.

The server embeds card and face metadata for the four Clash presets and three import examples for offline play. Cached and online printings take precedence except for the Attraction variants pinned in [preset_attractions.json](data/preset_attractions.json). To verify the bundled fields against the [catalog audit snapshot](docs/catalog-audit/full-audit.md), run `python3 tools/export_preset_oracle.py --check` with the bulk file at `data/oracle-cards.jsonl.gz`. Add future offline decks to `OFFLINE_DECKS` in that script and run it without `--check` to regenerate the file.

Sparky compiles `Core_effect` instructions and portable statics, including `Continuous_grant`. The validator rejects built-in-only effects and statics on either face. The [registry audit](docs/rules-audit/backlog.md#use-the-types-to-choose-a-batch) lists the cards that exercise each instruction.

Version 5 also accepts `{"kind":"look_at_library_top","public":false}` for a continuous private look. Set `public` to `true` to reveal the top card to everyone, including spectators. Neither grants permission to play it. Add `play_from_top` for that permission. An active `play_from_top` includes a private look even if the current card fails its filter. Use a one-shot effect for a temporary look.

Use `pod sim -verify-replays` or `refine run <id> --stage 2 --verify-replays` for a rules audit. The flag checks every recorded game offline and rejects the batch if any game fails, an invariant breaks, or replay diverges. It works for Stage 3 as well. Replaying decisions makes no additional model calls.

A game can replay exactly and still end in a loop. Both commands report the game number and seed whenever the loop detector stops play. To reproduce a game with seat rotation, keep the original base seed and run through that game number. The reports also identify games with no survivors separately from ordinary turn-limit draws.

Card coverage measures which definitions are implemented. It cannot establish that every interaction plays correctly. See the [playgroup rules audit](docs/PLAYGROUP_RULES_AUDIT.md) for a reproducible session, regression cases and the deck test results.

#### Connecting to a model

Table and the default OpenAI-compatible preset target `127.0.0.1:18655` with model `NemoChonk-Nano-95B-A7B-Preview` (TensorFold). Pod simulations use heuristics unless a model host is supplied. The OCaml clients require verified HTTPS off loopback and whenever an API key is supplied; for a trusted home LAN model server (literal RFC 1918, Tailscale CGNAT `100.64.0.0/10`, or loopback IPs only—never DNS hostnames, link-local `169.254.0.0/16`, or public IPs), pass the CLI-only `-allow-lan-http` flag alongside `-spark-api-key-file` (a `chmod 600` file). For remote TLS use a bare host and port such as `-spark-host models.example.com -spark-port 443` (`SPARK_HOST` and `SPARK_PORT` also work for Table). Choose a provider you trust with deck and game data.

To enable the lobby's **"Request Engine Upgrade"** button (escalating Scryfall-verified unsupported cards to a T3 Code webhook), pass both `-t3-webhook-url-file` (HTTPS URL) and `-t3-webhook-secret-file` (HMAC-SHA256 signing secret, both `chmod 600`), plus an explicit client-authorization flag: `-allow-seated-engine-upgrade` in standard mode, or `-allow-playtest-engine-upgrade` in `-playtest-invite-file` mode. For the Python compiler, supply the **name** of a secret-manager-provided environment variable when a key is needed, for example `--base-url https://models.example.com/v1 --api-key-env QUADRILLE_MODEL_KEY`. Inline `--api-key`, URL credentials, redirects and remote HTTP are rejected. Fix trust-chain or hostname failures at the endpoint.

### Monte Carlo Goldfish Simulator (`quadrille goldfish`)

```bash
# Inspect and validate a 100-card Commander decklist
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish inspect decks/aesi_simic_ramp.txt

# Pass the full catalog to resolve all cards in a plain-text guild deck
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish inspect \
  decks/meren_golgari_attrition.txt --catalog catalogs/edh_staples.sexp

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

Quadrille Table is a browser-based tabletop for 2–6 players with turn structure, priority tracking, hidden information, deck import and disk persistence.

> **Already running a public tunnel? Take the public route offline now or put the entire hostname behind [Cloudflare Access](https://developers.cloudflare.com/cloudflare-one/access-controls/applications/http-apps/self-hosted-public-app/) with an owner-only Allow policy until the upgrade is verified.** A public Cloudflare Tunnel, Quick Tunnel or Tailscale Funnel forwards traffic. It does not authenticate players. Binding to loopback still lets a tunnel reach the server. Older builds expose saved decks, deletion and compute to anyone who can reach them.

#### Rebuild and restart

1. In the deployment checkout containing the fix, rebuild both the server and browser assets. The full local verification includes the web build. Use the `oxcaml` switch with the dependencies in `quadrille.opam`, Node, Python 3 and OpenSSL.

   ```bash
   (cd web && npm ci)
   opam exec --switch=oxcaml -- dune build bin/main.exe
   ./scripts/verify.sh --fmt-changed
   ```

   Deploy `web/dist` as a unit, preserving file timestamps. The production build writes Brotli (`.br`) and gzip (`.gz`) copies beside hashed JavaScript and CSS. Table negotiates these at the original URLs and skips missing or older copies. A caching proxy must honor `Vary: Accept-Encoding` and the origin's cache policy, including `private, no-store` for playtests.

2. **Refinement is disabled by default.** Leave it disabled for a games-only server. The local `quadrille refine` CLI still works. To enable the owner's web workbench, generate a private random token once as the account that runs Table. Keep the file outside the repository, web root and shared folders. The following refuses to overwrite an existing file.

   ```bash
   token_file="$HOME/.config/quadrille/refine.token"
   (umask 077 && mkdir -p "$HOME/.config/quadrille" && set -C && openssl rand -hex 32 > "$token_file")
   ```

3. Keep the route restricted. Stop the old Table process in its terminal with Ctrl-C or stop its service. Preserve the existing `-data-dir`, back it up privately and review unexpected session or room changes. Start the rebuilt binary from the repository root, or update and restart the service with these arguments. Replace the example origin with the exact public HTTPS origin, including a non-default port if used. Omit the last flag and its value for games only.

   ```bash
   opam exec --switch=oxcaml -- dune exec quadrille -- table serve \
     -host 127.0.0.1 -port 8080 -static-dir web/dist \
     -allowed-origin https://table.example.com \
     -refine-token-file "$HOME/.config/quadrille/refine.token"
   ```

   For local-only play omit `-allowed-origin`. Open `http://127.0.0.1:8080/` and join a room. Keep the data directory private. The default is `$XDG_DATA_HOME/quadrille-table` or `~/.local/share/quadrille-table`. Use a dedicated `web/dist` for public assets. Leave `-allow-spark-host-override` off.

#### Verify before restoring access

Run these checks on the server in a second terminal. They print only status codes, send no Origin header and discard session data. Expect **200** for health and **401** for both anonymous refinement requests (**403** if disabled).

```bash
base=http://127.0.0.1:8080
api="$base/api/refine/sessions"
curl -q --noproxy '*' -sS -o /dev/null -w '%{http_code}\n' "$base/api/health"
curl -q --noproxy '*' -sS -o /dev/null -w '%{http_code}\n' "$api"
curl -q --noproxy '*' -sS -o /dev/null -w '%{http_code}\n' \
  -H 'Content-Type: application/json' --data '{}' "$api/check/run"

# Owner-enabled server only. Expect 200. Pass the header over stdin.
{ printf 'Authorization: Bearer '; cat "$HOME/.config/quadrille/refine.token"; } |
  curl -q --noproxy '*' -sS -o /dev/null -w '%{http_code}\n' -H @- "$api"
```

A seated owner can select **Refine Deck** in the desktop lobby and enter the 64 hex characters from the private file over loopback or HTTPS. Closing the workbench clears its in-memory credential. Every `/api/refine` request requires that bearer, including reads and requests without Origin. Room links, player seat tokens and Cloudflare headers grant no owner rights. Keep the token out of URLs, storage in the browser, build variables, support captures and logs. Disable logging of Authorization and cookies at proxies. Rotate by generating a new private file and restarting Table with it. To revoke all web access to refinement, restart without the flag.

#### Share with invited players

1. Use a named tunnel to `http://127.0.0.1:8080` on the same machine. Configure a [self-hosted Access application](https://developers.cloudflare.com/cloudflare-one/access-controls/applications/http-apps/self-hosted-public-app/) for **all paths**, including `/ws` and `/api/*`. Enable **Protect with Access** on the tunnel so `cloudflared` validates the application's token. Require HTTPS. Remove alternate public routes, bypass rules and direct port forwarding. Do not expose the Vite dev server, pod RPC or the model server.
2. Bypass caching for `/api/*` and purge any previously cached API responses. Test signed out in a private window. Both the home page and the sessions URL must require Access or deny entry. Confirm the owner can join and reconnect over `wss://table.example.com/ws` and that the workbench behaves as configured.
3. Allow only the intended playgroup, then verify an invited player can play and gets **401** or **403** on the sessions URL without the owner token. Share only a room link such as `https://table.example.com/?room=friday`. If any check fails, withdraw the route before troubleshooting or rolling back.

Table itself lets reachable clients join rooms and request game actions, including bot and card compilation work. Keep the edge policy in place. Browser origins must match the local loopback host and port or an explicit `-allowed-origin`. A non-browser client can omit or forge Origin. A room code identifies a game and provides no access control.

#### Optional private playtest

For a games-only instance, Table can also require a shared invitation before serving the client, API, or WebSocket. Use a separate data directory and exactly one public HTTPS origin. This mode disables deck refinement and bot host overrides. Create a dedicated invitation file outside the repository and static directory. Never reuse an owner token.

```bash
invite_file="$HOME/.config/quadrille/playtest.token"
(umask 077 && mkdir -p "$HOME/.config/quadrille" && set -C && openssl rand -hex 32 > "$invite_file")
opam exec --switch=oxcaml -- dune exec quadrille -- table serve \
  -host 127.0.0.1 -port 8080 -static-dir web/dist \
  -data-dir "$HOME/.local/share/quadrille-playtest/table" \
  -allowed-origin https://table.example.com -playtest-invite-file "$invite_file"
```

Open `https://table.example.com/?room=friday` and paste the invitation code, or share `https://table.example.com/join?room=friday#<invitation-code>` privately. The browser removes the fragment and exchanges it for a secure, HTTP-only cookie. An invitation admits anyone who has it to the whole instance. **Copy room link** only shares the room address. Sessions expire after 24 hours or a server restart. Rotate the file and restart to revoke the invitation. With the gate enabled, anonymous checks of `/api/health` and WebSocket upgrades should both return **403**.

#### Playing on the Observatory board

Rules-Enforced games open on the tilted board. Your cards stay below the center line. Select an opponent's portrait to view their battlefield and **Back to action** to resume automatic focus. Hover over a card or tap it to read it. The right-hand tabs open the library, graveyard, exile, and command zones. Use **All plays** for the complete list of legal actions.

- Select a spell, choose any highlighted target, and review the suggested sources. **Cast spell** confirms payment. A land play takes effect immediately. Spells with further choices continue to the next decision.
- If a spell can target both an opponent and their permanents, select **View** on their portrait to see their board. Choose a permanent or select **Target** on the portrait to target the player. You can inspect a face-down card when the game lets you see its identity.
- Right-click a card in hand or tap it and choose **Keep mana available** to reserve its unambiguous colored mana symbols. **Adjust mana** lets you request additional colors. Select a highlighted source to try another legal payment. If the hold conflicts, cancel to keep it or confirm its release explicitly. Activated abilities can spend reserved mana. Your hold stays selected for later casts.
- Choose an attacker and then a defending portrait. For blocks, pair a blocker and an incoming creature in either order. Select an assigned creature to undo. Confirm the assignments on the right.
- **Impact 3s** replays a spell targeting you or your permanents when it leaves the stack without a response prompt. **Skip** dismisses it. A live decision always takes precedence. Tilt, flames, and replay preferences are local to the browser. Table settings also offer the **Classic layout**.

In Rules-Enforced games, hover over a face-up **Lib** pile or tap it to inspect the card. **PLAY** appears when you can legally use that card. Open the pile to play the land, cast the spell, or choose among available actions. The Reality Chip lets you look while unattached and play while attached. Sensei's Divining Top shows the card during its look and reorder decision.

**Fourtop AI Bot Seats** — In the Rules-Enforced lobby, choose your deck, select **Heuristic** or **Sparky LLM**, then click **Fill Bots & Start**. Each open seat gets a random deck and personality, and the game starts immediately. Bots draw from a single shuffled pool of decks from `data/playgroup_pod.json` and top-level `decks/*.txt` files, avoiding duplicate commanders whenever possible. To pick a particular deck and personality, use **Customize bot…** on an open seat. With two or more players seated, **Start Rules Game** starts with just those players.

In Manual Sandbox, use **+ Add Bot** to choose a preset or paste a Moxfield/plain-text decklist and pick a persona (`Politician`, `Archenemy`, `Timmy`, or `Control`). Bots run in-process over an in-memory `Async.Pipe` and use the same `View.for_viewer` hidden-information firewall as human players. **Sparky LLM** adds `Social_ledger` table talk and falls back to **Heuristic** if Sparky is asleep. Pause/Resume or Undo anytime to fix triggers or take over a seat.

---

## Local secret checks and commit privacy

Install [Gitleaks](https://github.com/gitleaks/gitleaks) locally (`brew install gitleaks`, tested with 8.30.1). Run `./scripts/scan-secrets.py --staged` before committing and `./scripts/scan-secrets.py --history` to check all local refs. The scanner reports only file, line and rule for findings. Stage new files before checking them. Ignore rules do not protect previously tracked files.

To opt into automatic staged checks, first inspect `git config --get core.hooksPath` and existing hooks. If there is no hook setup to preserve, run `git config --local core.hooksPath .githooks` in the repository. This setting applies to shared worktrees too. Otherwise call `python3 scripts/scan-secrets.py --staged` from the existing pre-commit hook and propagate its exit status. Missing Gitleaks or a finding blocks the commit. No hosted workflow is required.

- On GitHub, use repository **Settings → Advanced Security** to check secret scanning, enable Secret Protection if needed and enable [push protection](https://docs.github.com/en/code-security/how-tos/secure-your-secrets/prevent-future-leaks/enable-push-protection). Review any alerts privately.
- For future commits, choose **Settings → Emails → Keep my email addresses private** in your GitHub account. Copy your exact [GitHub noreply address](https://docs.github.com/en/account-and-profile/how-tos/email-preferences/setting-your-commit-email-address), set it with `git config --local user.email "YOUR_GITHUB_NOREPLY_ADDRESS"` and verify with `git config --get user.email`. Existing history is unchanged.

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
| `decks/` | Six 100-card Commander lists led by Aesi, Prosper, Grand Arbiter Augustin IV, Aurelia, Meren, and Ruric Thar |
| `data/` | Exported 4-deck Bracket 3 playgroup pod (`playgroup_pod.json`); place local Scryfall `oracle-cards.jsonl.gz` here (gitignored) |
| `tools/` | Catalog and pod utilities, including the optional live Scryfall audit in `verify_guild_decks.py` |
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

# TensorFold / Local Model Server Runbook for Quadrille

This runbook documents the local OpenAI-compatible **TensorFold** (`NemoChonk-Nano-95B-A7B-Preview`) setup for batch-compiling Scryfall Commander cards into validated `Card.t` S-expressions (`cards.sexp`) and powering live Fourtop pod bots & runtime CR rules compilation.

---

## Default TensorFold endpoint and configuration

- **Host / Base URL**: `http://127.0.0.1:18655/v1` (or a private LAN IP with CLI-only `-allow-lan-http` + `-spark-api-key-file` on `quadrille table serve`)
- **Served Model ID**: `NemoChonk-Nano-95B-A7B-Preview`
- **Reasoning Defaults**:
  - `quadrille pod sim`, `quadrille pod agent`, and `Evaluator` default to strict `json_schema` mode with `reasoning_effort: "none"` (Tier-1 routine plays, 384 max tokens) and `reasoning_effort: "low"` (Tier-2 strategic plays & table talk, 768 max tokens); legacy `-thinking-t1`/`-thinking-t2` flags remain optional overrides.
  - Runtime card compilation (`Card_compiler`) and offline `tools/compile_catalog.py` default to `reasoning_effort: "low"` with prefix-cached prompts.

### Connect from another computer

For remote access over the wider internet, use a server with a trusted HTTPS certificate for the configured hostname, e.g. `-spark-host models.example.com -spark-port 443`. The OCaml model clients select verified HTTPS automatically for remote or keyed requests and never follow redirects or retry over cleartext.

For a trusted private LAN TensorFold host (literal RFC 1918, Tailscale CGNAT `100.64.0.0/10`, or loopback IP only — never public IPs, link-local `169.254.0.0/16`, or DNS hostnames), you may explicitly pass `-allow-lan-http` on the CLI alongside a private `chmod 600` `-spark-api-key-file`.

For a keyed Python endpoint, have a secret manager populate a process environment variable, then pass its name only. Keep the value out of command arguments, URLs and shell history. The default uses no credentials.

```bash
python3 tools/compile_catalog.py --benchmark --base-url https://models.example.com/v1 \
  --api-key-env QUADRILLE_MODEL_KEY
```

---

## Quick verification and workflow

`tools/compile_catalog.py` defaults to `http://127.0.0.1:18655/v1`, `--model NemoChonk-Nano-95B-A7B-Preview`, `--reasoning-effort low`, `--concurrency 12`, and `--max-tokens 2048`.

### 1. Check TensorFold Health / Models
```bash
curl -q --noproxy '*' -fsS http://127.0.0.1:18655/v1/models
```

### 2. Run the 12-Card Commander Benchmark & Validate OCaml Sexps
```bash
python3 tools/compile_catalog.py --benchmark --out /tmp/bench_tensorfold.sexp
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish validate-catalog /tmp/bench_tensorfold.sexp
```

### 3. Compile a Playgroup Decklist into a Validated Catalog
```bash
python3 tools/compile_catalog.py \
  --deck path/to/your_deck.txt \
  --out my_catalog.sexp

opam exec --switch=oxcaml -- dune exec quadrille -- goldfish validate-catalog my_catalog.sexp
```

### 4. Batch-Compile Scryfall Bulk `oracle-cards.json`
1. Download "Oracle Cards" (~160 MB JSON) from <https://scryfall.com/docs/api/bulk-data>.
2. Run with `--concurrency 12`:
```bash
python3 tools/compile_catalog.py \
  --scryfall-bulk oracle-cards.json \
  --limit 1000 \
  --concurrency 12 \
  --out scryfall_1000.sexp

opam exec --switch=oxcaml -- dune exec quadrille -- goldfish validate-catalog scryfall_1000.sexp
```

### 5. Simulate on the M4 Mac Mini with Your Compiled Catalog
```bash
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish simulate path/to/your_deck.txt \
  --catalog my_catalog.sexp \
  -n 5000 -t 8 -s ramp-first --domains 8 \
  --goal commander --goal mana:6
```

---

## Model Notes

- **NemoChonk-Nano-95B-A7B-Preview** (default via TensorFold on port `18655`) is the primary model for both live Fourtop bot pilots (`reasoning_effort: "none"` for routine plays, `"low"` for strategic/talk plays) and runtime/offline card compilation (`reasoning_effort: "low"` with prompt prefix caching).
- Alternative OpenAI-compatible models can be selected anytime with `-model <served-id>` (OCaml CLI) or `--model <served-id>` (`tools/compile_catalog.py`).

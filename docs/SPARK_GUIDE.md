# `sparky` (Windows 11 ARM64 RTX Spark N1X) Runbook for `edh-sim`

This runbook documents our native Windows 11 ARM64 **NVIDIA Flare `v0.7.3`** (`NVIDIA/hyperflare-inference`) setup on `sparky` for batch-compiling Scryfall Commander cards into validated `Card.t` S-expressions (`cards.sexp`) for `edh-sim`.

Running Flare natively on Windows avoids carving out RAM for WSL2 and uses Blackwell's native NVFP4/MXFP8 kernels + 7-token DSpark speculative decoding directly on the 64GB unified memory pool.

---

## Local Flare endpoint and configuration

- **Host / Base URL**: `http://127.0.0.1:8000/v1` (no API key required)
- **Served Model ID**: `inkling-2-mini` (`local-inference-lab/Inkling-2-Mini-FLARE`, revision `gb10` / `gb10-tp1`, NVFP4/MXFP8 + 7-token DSpark speculative decoding)
- **Concurrency & Cache**:
  - `max_concurrency: 16` (**hard static limit** — requests above 16 in flight are rejected; `tools/compile_catalog.py` defaults to `--concurrency 12` to leave headroom)
  - `733,184`-token live FP8 KV cache
  - Built-in prefix caching (our constant `SYSTEM_PROMPT` hits the prefix cache across every card in a batch)
- **Verified OpenAI API Behavior on Flare `v0.7.3`**:
  - `reasoning_effort: "low"`, `response_format: {"type": "json_object"}`, strict `response_format: {"type": "json_schema", ...}`, and `temperature: 0.0` all work cleanly
  - `quadrille pod sim` defaults to strict `json_schema` mode with `-thinking-t1 48` (Tier-1 routine plays) and `-thinking-t2 128` (Tier-2 strategic plays; table talk capped at 48), plus multi-turn per-seat priority threads for Flare KV-cache reuse; both `pod sim` and `pod agent` accept `-use-json-object` to fall back to unconstrained `json_object` mode
  - Thinking tokens are returned in `choices[0].message.reasoning_content` and clean JSON in `choices[0].message.content`
  - Even at `reasoning_effort: "low"`, reasoning consumes ~85–110 tokens and counts toward `max_tokens`, so use `--max-tokens >= 1024` (the script defaults to 2048)

### Launch Command on `sparky` (Native Windows 11 ARM64)

```powershell
flare run Inkling-2-Mini --gpus 0 --host 127.0.0.1 --port 8000 --max-concurrency 16 --mtp-draft-tokens 7 --memory-limit -6G
```

### Connect from another computer

Keep the keyless inference port on loopback. With an existing trusted SSH login, verify the server host key and leave this forward running on the Quadrille computer. Replace the example login and hostname.

```bash
ssh -N -o ExitOnForwardFailure=yes -L 127.0.0.1:8000:127.0.0.1:8000 user@spark.example.com
```

Use `-spark-host 127.0.0.1 -spark-port 8000` for the local end of the forward. No inbound firewall rule for Flare is needed. For direct remote access, use a server with a trusted HTTPS certificate for the configured hostname, e.g. `-spark-host models.example.com -spark-port 443`. The OCaml model clients select HTTPS automatically for remote or keyed requests. They never follow redirects or retry over cleartext.

For a keyed Python endpoint, have a secret manager populate a process environment variable, then pass its name only. Keep the value out of command arguments, URLs and shell history. The default uses no credentials.

```bash
python3 tools/compile_catalog.py --benchmark --base-url https://models.example.com/v1 \
  --api-key-env QUADRILLE_MODEL_KEY
```

---

## Quick verification and workflow

`tools/compile_catalog.py` defaults to `http://127.0.0.1:8000/v1`, `--model inkling-2-mini`, `--reasoning-effort low`, `--concurrency 12`, and `--max-tokens 2048`.

### 1. Check `sparky` Health / Models
```bash
curl -q --noproxy '*' -fsS http://127.0.0.1:8000/v1/models
```

### 2. Run the 12-Card Commander Benchmark & Validate OCaml Sexps
```bash
python3 tools/compile_catalog.py --benchmark --out /tmp/bench_inkling.sexp
opam exec --switch=oxcaml -- dune exec quadrille -- goldfish validate-catalog /tmp/bench_inkling.sexp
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
2. Run up to `--concurrency 16` (do not exceed `sparky`'s hard limit of 16):
```bash
python3 tools/compile_catalog.py \
  --scryfall-bulk oracle-cards.json \
  --limit 1000 \
  --concurrency 16 \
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

## Notes on Qwen4-35B-A3B vs. Inkling 2 Mini

- **Inkling 2 Mini** (currently live on `sparky` via Flare) is the ideal primary card-tagging compiler: ~20GB footprint leaves room for a 733k-token FP8 KV cache, 16 concurrent slots, and fast DSpark speculative decoding.
- **Qwen4-35B-A3B** (optional swap-in for long-context strategy/deck audits) uses ~22–25GB in 4-bit (or ~42GB in FP8/Q6_K) and can be pointed at `tools/compile_catalog.py` anytime with `--model <served-id>`.

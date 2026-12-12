# `sparky` (Windows 11 ARM64 RTX Spark N1X) Runbook for `edh-sim`

This runbook documents our native Windows 11 ARM64 **NVIDIA Flare `v0.7.3`** (`NVIDIA/hyperflare-inference`) setup on `sparky` for batch-compiling Scryfall Commander cards into validated `Card.t` S-expressions (`cards.sexp`) for `edh-sim`.

Running Flare natively on Windows avoids carving out RAM for WSL2 and uses Blackwell's native NVFP4/MXFP8 kernels + 7-token DSpark speculative decoding directly on the 64GB unified memory pool.

---

## Live `sparky` Endpoint & Configuration

- **Host / Base URL**: `http://192.168.1.179:8000/v1` (no API key required)
- **Served Model ID**: `inkling-2-mini` (`local-inference-lab/Inkling-2-Mini-FLARE`, revision `gb10` / `gb10-tp1`, NVFP4/MXFP8 + 7-token DSpark speculative decoding)
- **Concurrency & Cache**:
  - `max_concurrency: 16` (**hard static limit** — requests above 16 in flight are rejected; `tools/compile_catalog.py` defaults to `--concurrency 12` to leave headroom)
  - `733,184`-token live FP8 KV cache
  - Built-in prefix caching (our constant `SYSTEM_PROMPT` hits the prefix cache across every card in a batch)
- **Verified OpenAI API Behavior on Flare `v0.7.3`**:
  - `reasoning_effort: "low"`, `response_format: {"type": "json_object"}`, strict `response_format: {"type": "json_schema", ...}`, and `temperature: 0.0` all work cleanly
  - `quadrille pod sim` defaults to strict `json_schema` mode with `-thinking-t1 48` (Tier-1 routine plays) and `-thinking-t2 128` (Tier-2 strategic plays; table talk capped at 48), plus multi-turn per-seat priority threads for Flare KV-cache reuse; both `pod sim` and `pod agent` accept `-use-json-object` to fall back to unconstrained `json_object` mode
  - Thinking tokens are returned in `choices[0].message.reasoning_content` and clean JSON in `choices[0].message.content`
  - Even at `reasoning_effort: "low"`, reasoning consumes ~85–110 tokens and counts toward `max_tokens`, so always set `--max-tokens >= 1024` (the script default)

### Launch Command on `sparky` (Native Windows 11 ARM64)

```powershell
flare run Inkling-2-Mini --gpus 0 --host 0.0.0.0 --port 8000 --max-concurrency 16 --mtp-draft-tokens 7 --memory-limit -6G
```

### Windows Defender Firewall Rule on `sparky` (Required for LAN Access)

If `curl http://192.168.1.179:8000/v1/models` times out from the Mac Mini while `sparky` is online, Windows Defender Firewall is dropping inbound TCP 8000. Run once in an elevated PowerShell on `sparky`:

```powershell
New-NetFirewallRule -DisplayName "NVIDIA Flare 8000" -Direction Inbound -Protocol TCP -LocalPort 8000 -Action Allow -Profile Private,Domain
```
*(If `sparky`'s network profile is set to Public, either switch the LAN adapter to Private or include `Public` in `-Profile`.)*

---

## Quick Verification & Workflow (from Mac Mini)

`tools/compile_catalog.py` defaults to `http://192.168.1.179:8000/v1`, `--model inkling-2-mini`, `--reasoning-effort low`, `--concurrency 12`, and `--max-tokens 1024`.

### 1. Check `sparky` Health / Models
```bash
curl -s http://192.168.1.179:8000/v1/models
```

### 2. Run the 12-Card Commander Benchmark & Validate OCaml Sexps
```bash
python3 tools/compile_catalog.py --benchmark --out /tmp/bench_inkling.sexp
dune exec edh-sim -- validate-catalog /tmp/bench_inkling.sexp
```

### 3. Compile a Playgroup Decklist into a Validated Catalog
```bash
python3 tools/compile_catalog.py \
  --deck path/to/your_deck.txt \
  --out my_catalog.sexp

dune exec edh-sim -- validate-catalog my_catalog.sexp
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

dune exec edh-sim -- validate-catalog scryfall_1000.sexp
```

### 5. Simulate on the M4 Mac Mini with Your Compiled Catalog
```bash
dune exec edh-sim -- simulate path/to/your_deck.txt \
  --catalog my_catalog.sexp \
  -n 5000 -t 8 -s ramp-first --domains 8 \
  --goal commander --goal mana:6
```

---

## Notes on Qwen4-35B-A3B vs. Inkling 2 Mini

- **Inkling 2 Mini** (currently live on `sparky` via Flare) is the ideal primary card-tagging compiler: ~20GB footprint leaves room for a 733k-token FP8 KV cache, 16 concurrent slots, and fast DSpark speculative decoding.
- **Qwen4-35B-A3B** (optional swap-in for long-context strategy/deck audits) uses ~22–25GB in 4-bit (or ~42GB in FP8/Q6_K) and can be pointed at `tools/compile_catalog.py` anytime with `--model <served-id>`.

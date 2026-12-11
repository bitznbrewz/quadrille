# RTX Spark (64 GB, Windows 11) — Morning Setup Checklist

> **Prepared overnight** from Grok 4.7 research against NVIDIA's official RTX Spark Windows recipes (`build.nvidia.com/rtx-spark/running-llamacpp`, `nvidia.github.io/local-ai-inference-recipes`), Hugging Face model APIs (8 Dec 2026), and `llama.cpp` release **b13093** (9 Dec 2026).

## Bottom Line: Windows 11 Native vs. WSL2

- **Run on Native Windows 11 ARM64 with `llama.cpp` (`llama-server.exe`, CUDA 13.5 ARM64 build)** — **NOT WSL2**, NOT vLLM, NOT TensorRT-LLM, and NOT NIM.
  - **Why NVIDIA recommends native `llama.cpp` on RTX Spark:** NVIDIA's official Windows playbook marks `llama.cpp` Windows ARM64 CUDA as **Native** execution. TensorRT-LLM dropped Windows/WSL support after v0.17.0 (Feb 2025); vLLM has no official Windows build (the community ARM64 port does not load Qwen4-35B-A3B); NIM containers are Linux.
  - **Why NOT WSL2 on 64 GB:** CUDA full unified-memory migration is absent on both native Windows and WSL2, and WSL2 defaults to capping RAM at half the host (~32 GB)—too small for Qwen4-35B-A3B.
  - **One known trade-off:** `llama-server` supports continuous batching (`--cont-batching`), unified KV (`--kv-unified`), OpenAI HTTP, and grammar-constrained JSON out of the box, *but* cross-slot shared prefix KV reuse (`--slot-attach`, PR `#30970`) is not yet merged—so concurrent games on different slots may re-prefill the shared system prompt. Only explore WSL2 + SGLang (`lmsysorg/sglang:inkling-2-mini`) later *if* morning benchmarks show prefix re-prefill dominating latency.
- **Models (load ONE at a time on 64 GB unified RAM):**
  1. **Start with Inkling 2 Mini NVFP4** — [`ggml-org/Inkling-2-Mini-GGUF`](https://huggingface.co/ggml-org/Inkling-2-Mini-GGUF), file `Inkling-2-Mini-NVFP4.gguf` (**17.63 GB**). Looped MoE (26.4B total / 3.4B active / ~5.4B effective across 3 loop passes). Leaves plenty of RAM for Windows + 4 concurrent Commander slots (`--parallel 4 --ctx-size 32768`).
  2. **"Qwen 4 34B" is actually [`Qwen/Qwen4-35B-A3B`](https://huggingface.co/Qwen/Qwen4-35B-A3B)** (released 4 Dec 2026, MoE: 35B main / 3B active + 20B n-gram table). Its 44 GiB NVFP4 safetensors will *not* fit comfortably with Windows on 64 GB; use Unsloth's GGUF **`unsloth/Qwen4-35B-A3B-GGUF` `UD-Q4_K_XL`** (**36.24 GB**, split across 2 files) with tighter concurrency (`--parallel 2 --ctx-size 16384`). Do **not** download BF16, FP8, Q8, or 44 GiB NVFP4 safetensors on this 64 GB SKU.

---

## Step-by-Step Morning Runbook (PowerShell on the RTX Spark)

> Use `curl.exe` (not PowerShell's `curl` alias). Remember: RTX Spark N1X is **Windows 11 ARM64**—do **not** install x64 drivers, x64 CUDA zips, or x64 Python wheels.

### Step 1 — Confirm Hardware, ARM64 OS, Driver & CUDA (≥ 13.5)

```powershell
$env:PROCESSOR_ARCHITECTURE
systeminfo | findstr /B /C:"OS Name" /C:"OS Version" /C:"System Type" /C:"Total Physical Memory"
nvidia-smi
```

- **Check:** `ARM64`, Windows 11, ~64 GB RAM, Blackwell GPU, driver installed, and **CUDA Version 13.5 or newer**.
- If `nvidia-smi` is missing or CUDA < 13.5, install the latest **Windows 11 ARM64** RTX Spark driver from [nvidia.com/drivers](https://www.nvidia.com/drivers/) and reboot. (Full CUDA Toolkit is *not* needed—`cudart` ships in Step 2.)
- If NVIDIA App exposes a GPU memory slider on this 64 GB unit, leave **at least 12 GB** for Windows.

### Step 2 — Install `llama.cpp` b13093 (Windows ARM64, CUDA 13.5)

Check you have **~25 GB free** for Inkling (or **~65 GB free** if also testing Qwen4) under `%USERPROFILE%\.cache\huggingface\hub`, then run:

```powershell
New-Item -ItemType Directory -Force C:\llama.cpp | Out-Null
$rel = "https://github.com/ggml-org/llama.cpp/releases/download/b13093"
Invoke-WebRequest "$rel/llama-b13093-bin-win-cuda-13.5-arm64.zip" -OutFile "$env:TEMP\llama.zip"
Invoke-WebRequest "$rel/cudart-llama-bin-win-cuda-13.5-arm64.zip" -OutFile "$env:TEMP\cudart.zip"
Expand-Archive "$env:TEMP\llama.zip" -DestinationPath C:\llama.cpp -Force
Expand-Archive "$env:TEMP\cudart.zip" -DestinationPath C:\llama.cpp -Force
Get-ChildItem C:\llama.cpp -Recurse -Filter llama-server.exe | Select-Object -ExpandProperty FullName
Get-ChildItem C:\llama.cpp -Recurse -Filter cudart64_*.dll | Select-Object -ExpandProperty Name
```

- **Verify:** `llama-server.exe` and `cudart64_*.dll` sit in the **same directory** (flatten nested subfolders if `Expand-Archive` created one).

### Step 3 — Get Your LAN IP & Open Port 8080 for Your Mac

```powershell
Get-NetIPAddress -AddressFamily IPv4 |
  Where-Object { $_.IPAddress -notlike "127.*" -and $_.PrefixOrigin -ne "WellKnown" } |
  Select-Object IPAddress, InterfaceAlias

New-NetFirewallRule -DisplayName "llama-server 8080" -Direction Inbound -Protocol TCP -LocalPort 8080 -Action Allow
```

- Note the `IPAddress` (e.g., `192.168.x.y`).
- **Security note:** Never pass `--tools` or `--agent` to `llama-server.exe`.

### Step 4 — Launch Inkling 2 Mini NVFP4 (Recommended First Model)

First launch downloads **17.63 GB**. Keep this PowerShell window open:

```powershell
cd C:\llama.cpp
.\llama-server.exe `
  -hf "ggml-org/Inkling-2-Mini-GGUF" `
  -hff "Inkling-2-Mini-NVFP4.gguf" `
  -ngl 999 `
  --host 0.0.0.0 `
  --port 8080 `
  --jinja `
  --parallel 4 `
  --kv-unified `
  --cont-batching `
  --cache-prompt `
  --ctx-size 32768 `
  --batch-size 2048 `
  --ubatch-size 512
```

- **Verify in the startup log:** All layers offloaded to GPU (if it falls back to ARM64 CPU, stop immediately), and Task Manager still shows several GB of free RAM. (`--ctx-size 32768` with `--kv-unified` is one shared pool across all 4 slots.)

### Step 5 — Smoke Tests on the Spark (Second PowerShell Window)

1. **Health check:**
   ```powershell
   curl.exe http://127.0.0.1:8080/v1/models
   ```
2. **Short reply (`reasoning_effort: "off"` avoids long thinking traces):**
   ```powershell
   curl.exe http://127.0.0.1:8080/v1/chat/completions `
     -H "Content-Type: application/json" `
     --data-binary "@-" @'
   {"model":"local","messages":[{"role":"user","content":"Reply with exactly the word OK and nothing else."}],"max_tokens":64,"temperature":0,"reasoning_effort":"off"}
   '@
   ```
3. **Longer reply sanity check (important!):** Ask for ~250 words on a Magic rule (e.g. layers). A Nov 2026 DGX Spark report noted earlier llama.cpp CUDA bugs causing Inkling corruption past ~96 tokens—confirm b13093 outputs clean prose past 200 tokens. If you see garbage text, stop and jump to Step 7 (Qwen4).
4. **Grammar-constrained JSON check** (uses the full OpenAI `json_schema.schema` wrapper required by `llama.cpp` `#31616`—the OCaml simulator already sends this exact format!):
   ```powershell
   curl.exe http://127.0.0.1:8080/v1/chat/completions `
     -H "Content-Type: application/json" `
     --data-binary "@-" @'
   {"model":"local","messages":[{"role":"user","content":"Pick a move."}],"max_tokens":128,"temperature":0,"reasoning_effort":"off","response_format":{"type":"json_schema","json_schema":{"name":"move","schema":{"type":"object","properties":{"action":{"type":"string"},"confidence":{"type":"number"}},"required":["action","confidence"],"additionalProperties":false}}}}
   '@
   ```
5. **Concurrent 2-slot batch check** (watch prompt-eval & eval tok/s in the server window):
   ```powershell
   1..2 | ForEach-Object -Parallel {
     curl.exe http://127.0.0.1:8080/v1/chat/completions -H "Content-Type: application/json" --data-binary "{\"model\":\"local\",\"messages\":[{\"role\":\"user\",\"content\":\"Game $_. Reply with a short JSON object.\"}],\"max_tokens\":128,\"temperature\":0,\"reasoning_effort\":\"off\",\"response_format\":{\"type\":\"json_object\"}}"
   } -ThrottleLimit 2
   ```

### Step 6 — Connect From Your Mac & Run a Real Commander Game!

On your Mac (inside this workspace):

```bash
# 1. Verify LAN reachability
curl http://<WINDOWS_LAN_IP>:8080/v1/models

# 2. Run 1 live 4-player Commander game with all 4 seats talking to your RTX Spark + full transcript (including secret bluff plans!)
opam exec --switch=oxcaml -- dune exec bin/main.exe -- \
  sim -n 1 -concurrency 1 -seed 2026 \
  -spark-host <WINDOWS_LAN_IP> -spark-port 8080 \
  -transcript -reveal-private -save-replay game1.sexp

# 3. Or run 4 concurrent pods in parallel (matching --parallel 4 on llama-server):
opam exec --switch=oxcaml -- dune exec bin/main.exe -- \
  sim -n 4 -concurrency 4 -seed 1000 \
  -spark-host <WINDOWS_LAN_IP> -spark-port 8080
```

### Step 7 — Optional: Try Qwen4-35B-A3B (`UD-Q4_K_XL`, 36.24 GB)

**Ctrl+C Inkling first** (only load one model at a time on 64 GB!). Because 36.24 GB + Windows is tight, start with `--parallel 2 --ctx-size 16384`:

```powershell
cd C:\llama.cpp
.\llama-server.exe `
  -hf "unsloth/Qwen4-35B-A3B-GGUF" `
  -hff "UD-Q4_K_XL/Qwen4-35B-A3B-UD-Q4_K_XL-00001-of-00002.gguf" `
  -ngl 999 `
  --host 0.0.0.0 `
  --port 8080 `
  --jinja `
  --parallel 2 `
  --kv-unified `
  --cont-batching `
  --cache-prompt `
  --ctx-size 16384 `
  --batch-size 2048 `
  --ubatch-size 512
```

- If `llama-server.exe` OOMs on load, stay on **Inkling 2 Mini NVFP4**.
- Model-card sampling guidance: thinking off → `temperature 0.7, top_p 0.8, top_k 20`; thinking on → `temperature 1.0, top_p 0.95, top_k 20`. Keep `reasoning_effort` at `"off"` (Tier-1) or `"low"` (Tier-2) for fast sim runs.

---

## Unknowns to Measure Tomorrow Morning
1. Your exact OEM board's memory bandwidth (273 GB/s vs ~300 GB/s) and NIC (10GbE vs ConnectX-7).
2. Exact single-stream and 4-slot batched **tok/s** on your 64 GB SKU (from `llama-server`'s `prompt-eval` / `eval` console lines).
3. Whether `llama.cpp` b13093 produces clean long replies (>200 tokens) on Inkling 2 Mini NVFP4 without the earlier Nov 2026 CUDA regression.
4. Whether prefix re-prefill across concurrent slots is noticeable—if so, the follow-up experiment is WSL2 Ubuntu (raising `.wslconfig` memory) + `lmsysorg/sglang:inkling-2-mini` for Inkling only.

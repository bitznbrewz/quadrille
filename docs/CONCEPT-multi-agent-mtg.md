# Concept: Multi-Agent Magic: The Gathering Commander Simulator

> **Status:** Ideation & Architecture Concept Only (no code, scaffolding, or dependencies).  
> **Scope:** A 4-player Commander (EDH) multi-agent simulator for Aaron's playgroup. Sibling to—but architecturally separate from—the OCaml Monte Carlo goldfish simulator, built around a **Jane Street-style OCaml event/RPC server** and calibrated to Aaron's actual inference sources (**64 GB basement NVIDIA Spark**, **Google AI Ultra**, and **X Premium**).

## Executive Summary

A goldfish simulator answers *"How fast and consistently does my deck execute its own plan in a vacuum?"* A **multi-agent Commander simulator** answers a fundamentally different set of questions for a playgroup:

- How does this deck actually perform against three real interactive decks at our table?
- Does a deck win because it is too strong, or because it flies under the radar until turn 7 while two other decks trade removal?
- What happens to win rates, game length, and table dynamics when someone swaps in interaction, cuts ramp, or brings a new commander?

To answer those questions faithfully, four isolated AI agents must each pilot a real 100-card Commander deck through a **single authoritative rules engine**, reading real Oracle card text, consulting the **Comprehensive Rules (CR)** and card rulings when tricky interactions arise, negotiating through **non-binding table talk**, and executing **faster than real time** (minutes—or batched throughput of many games per hour—rather than 60–120 minutes per paper game).

---

## 1. Prior Art

### Bottom Line

Yes—most individual pieces of this system already exist in open source or academic literature, and one recent project comes remarkably close, though nothing yet combines **real-rules Commander**, **rich non-binding politics**, **grounded Comprehensive Rules lookup**, and **faster-than-real-time batch throughput** for playgroup deck testing. Mature open-source rules engines (**XMage** and **Forge**) already enforce nearly the entire 28,000–32,000+ card pool including multiplayer Commander, and Forge includes a headless CLI simulator (`forge sim`), though only with non-political heuristic bots. The single closest existing project is **[mage-bench](https://mage-bench.com)** ([`GregorStocks/mage-bench`](https://github.com/GregorStocks/mage-bench)), which bridges frontier LLMs into **XMage** via MCP to play automated 1v1 and multiplayer Commander matches—including table chat/politics—as an LLM reasoning benchmark. For negotiation under imperfect information, Meta's **CICERO** ([*Science*, 2022](https://doi.org/10.1126/science.ade9097)) provides the clearest blueprint for coupling strategic reasoning with natural-language dialogue. The open gap—and the core design target here—is engineering a simulator optimized for **speed, cost efficiency, repeatable playgroup persona fidelity, and rules-grounded tactical play** rather than slow exhibition benchmarks.

---

### 1.1 Rules Engines & Virtual Tabletops

| Project | Rules Enforcement | Commander Support | Card Pool | Built-in AI / Headless | Relevance to This Concept |
| :--- | :--- | :--- | :--- | :--- | :--- |
| **[XMage](https://github.com/magefree/mage)** | Full (authoritative Java server) | Yes (up to 10 players, command zone, tax, color identity) | ~32,000+ cards (fluent Java API) | Heuristic AI; client-server architecture | Strict server-side hidden info makes it ideal for multi-agent isolation; already proven as an LLM backend by `mage-bench`. |
| **[Forge](https://github.com/Card-Forge/forge)** | Full (Java engine + card script DSL) | Yes (multiplayer FFA/teams) | ~28,000+ cards (text script DSL) | Heuristic AI + native headless CLI (`forge sim -f Commander`) | Strongest existing precedent for batch headless Commander simulation; AI is purely heuristic and non-political. |
| **MTG Arena GRE / GRP** *(WotC)* | Full (proprietary C++ + CLIPS) | Brawl / Historic Brawl (1v1; no 4-player FFA) | Arena card pool | Internal RoboQA overnight headless fuzzing | Best-documented production architecture for card-text parsing: Python **Game Rules Parser (GRP)** auto-compiles ~80% of new cards from English text into **CLIPS** production rules; ~20% hand-coded (Alex Werner, *"On Whiteboards, Naps, and Living Breakthrough"*, `magic.wizards.com`, July 2023). |
| **[Cockatrice](https://github.com/Cockatrice/Cockatrice)** | **None** (manual virtual tabletop) | Yes (manual) | All cards via Oracle DB | None | Useful contrast: zero rules enforcement gives paper-like speed and social shorthand, but requires players to enforce every trigger and rule—unworkable for autonomous LLMs without silent rule drift. |

**Key Engineering Lesson from Rules Engines:** Re-implementing all of Magic's Comprehensive Rules (especially Layers 1–7, replacement effects, and 30,000+ bespoke cards) from scratch is a multi-year effort. Even Wizards of the Coast uses a hybrid parser + manual override pipeline (GRP → CLIPS/C++) and still relies on nightly headless simulation (**RoboQA**) to catch soft-locks and rule edge cases.

---

### 1.2 Academic Work: Complexity, Search/RL, Code Generation, and Negotiation AI

1. **Theoretical Complexity — MTG Is Turing Complete**
   - Churchill, Biderman, and Herrick, *"Magic: The Gathering is Turing Complete"* ([arXiv:1904.09828](https://arxiv.org/abs/1904.09828), FUN 2021).
   - Proves that determining the winner of a tournament-legal game of Magic is undecidable (reducible to the Halting Problem), even with zero hidden information and all moves forced.
   - *Design implication:* No rules engine or search agent can statically guarantee game termination. The simulator *must* enforce hard loop detection (mirroring CR 729), step/turn budgets, and shortcut protocols.

2. **MCTS, Imperfect Information, and RL for MTG**
   - **Ensemble Determinization MCTS:** Cowling, Ward, and Powley, *"Ensemble Determinization in Monte Carlo Tree Search for the Imperfect Information Card Game Magic: The Gathering"* (*IEEE TCIAIG*, 2012, [DOI: 10.1109/TCIAIG.2012.2204883](https://doi.org/10.1109/TCIAIG.2012.2204883)). Landmark study applying determinized MCTS, rollout heuristics, and binary move-generation trees to a simplified MTG ruleset.
   - **Causal RL Benchmark:** *MTG-Causal-RL* (*"Causal Reinforcement Learning for Complex Card Games: A Magic The Gathering Benchmark"*, [arXiv:2605.06066](https://arxiv.org/abs/2605.06066), 2026) formalizes partial observation (3,077-dim state) and masked action spaces (478 actions) in a Gymnasium environment.
   - **Deck-Scoped AlphaZero on XMage:** **MageZero** (`WillWroble/MageZero` on GitHub) wraps XMage with a graph neural network (GNN) state encoder and PUCT search, decomposing MTG into **deck-specific subgames** rather than attempting a universal 30,000-card RL policy. That scoping insight ("optimize for a known deck/pod rather than all of Magic") directly applies to a playgroup simulator.
   - **Card Representations & Drafting:** Bertram et al., *"Learning With Generalised Card Representations for 'Magic: The Gathering'"* ([arXiv:2407.05879](https://arxiv.org/abs/2407.05879), IEEE CoG) and *"AI solutions for drafting in Magic: the Gathering"* ([arXiv:2009.00655](https://arxiv.org/abs/2009.00655)) show how card-text embeddings generalize synergy evaluation to unseen cards.

3. **Card Text → Executable Code**
   - Ling et al., *"Latent Predictor Networks for Code Generation"* (ACL 2016, [arXiv:1603.06744](https://arxiv.org/abs/1603.06744)) introduced the classic MTG and Hearthstone card-text-to-code datasets, showing that mixed structured attributes (mana cost, power/toughness, types) plus templated natural language can be compiled into executable code with copy-augmented sequence models.

4. **LLM Agents in Other Card Games (Hearthstone)**
   - Poglitsch, Bardakji, and Pirker, *"Performance Of Large Language Models As Hearthstone Agents"* (2026, using the Sabberstone simulator) benchmarked frontier and mini models (GPT-4o, o3-mini, GPT-5-mini) directly piloting Hearthstone decks. Key finding: prompting structure mattered enormously—**Directed Acyclic Graph (DAG) prompting** outperformed Chain-of-Thought and ReAct, with ReAct performing noticeably worse in complex card-game states.
   - Ma and Wang, *"Build, Don't Play: Self-Improving LLM Research Agents Develop a Hearthstone Battlegrounds AI That Rivals Top Players"* ([arXiv:2610.33845](https://arxiv.org/abs/2610.33845), 2026) highlight a sobering ceiling: LLMs perform poorly when forced to make fast, dense tactical decisions directly in real time, motivating **tiered/hybrid architectures** where LLMs handle high-level strategy and cheap routines/heuristics handle mechanical execution.

5. **Natural-Language Negotiation & Deception (Diplomacy / CICERO & Benchmarks)**
   - Meta FAIR (Bakhtin, Brown et al.), *"Human-level play in the game of Diplomacy by combining language models with strategic reasoning"* (*Science*, Dec 2022, [DOI: 10.1126/science.ade9097](https://doi.org/10.1126/science.ade9097)). **CICERO** achieved top-10% human performance in 7-player *Diplomacy* by separating **intent-grounded strategic planning** from **dialogue generation**—preventing the language model from making promises disconnected from actual board reality.
   - Subsequent 2025–2026 negotiation and deception benchmarks (e.g., *TERMS-Bench*, *DecepEval*, *KnownLieBench*) emphasize distinguishing **intentional tactical bluffing** from **unintentional hallucination**—a crucial distinction when LLM agents bluff counterspells in Commander.

---

### 1.3 Recent Projects: LLMs Playing MTG & Commander (Web + X Survey)

*(Note: Direct X archive search APIs were not connected during the Grok 4.7 pass and X's web search sits behind a login wall; verified X posts below were opened directly, while the remaining projects were verified via GitHub, Hacker News, Reddit, and project sites.)*

- **Verified X Post — `JevAI` on XMage (`@OpenRouter`, 21 Sep 2026):** [OpenRouter feature post](https://x.com/OpenRouter/status/2102125765773144286) highlighting [`ShiftSad/mage` (`Mage.Player.JevAI`)](https://github.com/ShiftSad/mage/tree/master/Mage.Server.Plugins/Mage.Player.JevAI). Code lists legal plays and keeps mana payment in code; a fast small decision model (Jev) picks moves or breaks ties inside XMage's search (**11–6–3** vs. stock bot in hybrid mode, median **540 ms/call**, **~$0.01–$0.02/game**). 1v1 only, no table talk—strongly validates keeping mana payment & search hooks in code.
- **[mage-bench](https://mage-bench.com)** ([`GregorStocks/mage-bench`](https://github.com/GregorStocks/mage-bench), [Show HN Feb 2026](https://news.ycombinator.com/item?id=47049227)): Closest real-rules 4-player Commander loop (XMage + Java MCP bridge + Python orchestrator, `round-robin-commander`). Crucially, the author reported on HN that **free-form chat failed as politics** (*"they haven't really talked to each other... mostly just interpreted the prompts as 'you should have a running monologue in chat'"*) and that full LLM seats were slower and weaker than XMage's heuristic AI—directly validating our **gated talk windows + `SILENT`-by-default + CICERO private-plan separation**.
- **[`lyramakesmusic/mtgsim_for_agents`](https://github.com/lyramakesmusic/mtgsim_for_agents)** (Aug 2026): The mirror-image project—2–4 seats with public `table_talk`, private `thinking`, genuine bluffing, deals, betrayals, and a `local:` LM Studio/`llama.cpp` seat—*but* **the LLMs act as the rules engine**, leading to missed rules (e.g., mind-controlled creatures lingering after their owner loses) and 10-minute stall timeouts.
- **Fast Rules-Engine Bridges & High-Throughput Alternatives:**
  - [`mattshoe/mtg-battle-bots`](https://github.com/mattshoe/mtg-battle-bots) (Sep 2026): Forge bridge (~33,956 cards) that answers boring prompts in Java and sends only **~30 judgment calls/game** to an LLM (**~2 min/game** via API)—validating our Tier-0 compression approach.
  - [`Epistemic-Technology/mtg-engine`](https://github.com/Epistemic-Technology/mtg-engine) (**Antikythera**, Rust): ~22k cards, ~20k rules tests (including tests converted from XMage), **~3,800 games/sec/core** with random bots, plus an `aky-mcp` legal-action server (currently 2-player). Major sidecar candidate alongside XMage and Forge!
  - [`Divinci-AI/divinci-table`](https://github.com/Divinci-AI/divinci-table) (Sep 2026): 4-player local table with private hands, ~0.35 s/decision small models, and local voice/character replies, but simplified paraphrased rules rather than full CR.
  - [`KoalaTrapLord/commander-ai-lab`](https://github.com/KoalaTrapLord/commander-ai-lab), [`lumlaolao/spike-eval`](https://github.com/lumlaolao/spike-eval), [`wingedsheep/mtg-llm-benchmark`](https://github.com/wingedsheep/mtg-llm-benchmark), [`agentstcg.live`](https://agentstcg.live), and [`wanqizhu/mtg-benchmark`](https://github.com/wanqizhu/mtg-benchmark).
- **OCaml Ecosystem Check:** Zero existing OCaml MTG rules engines or Commander simulators were found. The closest Jane Street-style OCaml server precedent is [`arpjw/exchange-in-a-box`](https://github.com/arpjw/exchange-in-a-box) (deterministic order book, pure core, `Async` worker, `Incremental`, checksummed journal)—confirming our architectural pattern is genuinely novel in the MTG domain.

---

### 1.4 Verified vs. Speculative / Unverified Separation

| Category | Verified Directly from Cited Sources | Unverified / Speculative (Needs Direct Inspection Before Relying On) |
| :--- | :--- | :--- |
| **Rules Engines** | XMage (Java, client-server, ~32k cards, Commander up to 10 players) and Forge (Java, ~28k cards, headless `sim` CLI) enforce full MTG rules; Cockatrice has zero rules enforcement; Arena GRE uses C++ + CLIPS with a Python GRP parsing ~80% of cards. | Exact wall-clock ms-per-game overhead of XMage vs. Forge in 4-player Commander when stripped of GUI/network waits; exact bug rates on niche Commander cards in Aaron's specific decks. |
| **LLM Commander Projects** | `mage-bench` exists on GitHub (`GregorStocks/mage-bench`) and `mage-bench.com`, wraps XMage via MCP, supports multiplayer Commander, Elo tracking, and chat/negotiation; `AgentsTCG.live` was announced as a persona-driven LLM Commander stream. | Exact MCP schema, chat-window protocol, token cost per game, and wall-clock speed of `mage-bench` Commander games; whether `AgentsTCG.live` uses a full rules engine or partial/LLM-adjudicated rules. |
| **Academic Results** | MTG Turing-completeness (Churchill et al., 2019/2021), determinized MCTS for MTG (Cowling et al., 2012), card-to-code datasets (Ling et al., 2016), CICERO in Diplomacy (*Science*, 2022), MTG-Causal-RL (2026), and Hearthstone LLM agent benchmarks (Poglitsch et al., 2026; Ma & Wang, 2026). | Whether DAG prompting gains from 1v1 Hearthstone transfer directly to 4-player Commander stack wars; whether frontier LLMs in 2026 can reliably execute 3+ card Commander infinite combos without explicit deck primers. |
| **Playgroup Simulation Niche** | No verified public system targets **fast batched 4-player Commander testing with custom playgroup personas + CR RAG** as a sibling to a goldfish simulator. | Private or unindexed hobbyist forks of Forge/XMage may exist, so a quick repo audit of `mage-bench` and `Forge` should be Step 0 before designing from scratch. |

---

## 2. Architecture: One Agent per Player, One Authoritative Engine

### 2.1 High-Level Topology & Engine-vs-Agent Boundary

The foundational invariant is **strict separation of rules authority from player agency**:

- **One Authoritative Rules Engine (GRE)** owns the single source of truth: all zones, card instances, timestamps, continuous effects (Layer 1–7, CR 613), state-based actions (CR 704), stack objects, commander tax & combat damage ledgers, and a **seeded PRNG** (enabling deterministic replay and A/B deck comparisons on identical shuffles).
- **Four Isolated Player Agents** (Seats 0–3) each hold an independent context, private scratchpad, deck primer, and persona. An agent *never* mutates game state directly and *never* sees raw engine memory.
- **Orchestrator / Match Runner** mediates between the engine, the four agents, the table-talk channel, and the read-only Comprehensive Rules / Scryfall Rulings store.

```mermaid
flowchart TD
    subgraph Engine["Authoritative Rules Engine (Single Source of Truth)"]
        GS["Full Game State + Seeded PRNG"]
        AP["Auto-Pass / Auto-Tap / Loop Guard"]
        PROJ["Per-Seat Redacted View Projector"]
        VAL["Action Validator & Executor"]
    end

    subgraph Knowledge["Read-Only Knowledge Layer"]
        ORA["Scryfall Oracle Text & Rulings Cache"]
        CR["Comprehensive Rules (CR) Hybrid RAG"]
    end

    subgraph Talk["Turn-Structured Table Talk Bus"]
        CHAT["Public Table Log (Bounded Windows)"]
    end

    subgraph Agents["Isolated Player Agents (1 per Seat)"]
        A0["Seat 0 Agent + Private Ledger"]
        A1["Seat 1 Agent + Private Ledger"]
        A2["Seat 2 Agent + Private Ledger"]
        A3["Seat 3 Agent + Private Ledger"]
    end

    GS --> AP
    AP -->|"Meaningful decision point"| PROJ
    PROJ -->|"Redacted Observation + Legal Choices"| A0 & A1 & A2 & A3
    CHAT <-->|"Public Utterances / SILENT"| A0 & A1 & A2 & A3
    Knowledge -.->|"On-demand Tool Lookup"| A0 & A1 & A2 & A3
    A0 & A1 & A2 & A3 -->|"Structured Action Intent"| VAL
    VAL -->|"State Transition / Retry Error"| GS
```

**Why never let an LLM be the rules engine?** LLMs silently drop mandatory triggers, miscompute replacement effects and layer ordering, miscount mana, and accidentally leak hidden information across seats. Conversely, a pure heuristic engine (like Forge's native AI) cannot understand nuanced Commander combos, negotiate alliances, or respond to a new card's political value.

**Build vs. Wrap for the Engine:**
- **Option A — Wrap XMage or Forge Headless (Recommended starting point):** Immediate access to ~28,000–32,000+ cards and years of layer/SBA debugging. Trade-off: JVM memory footprint, harder to clone/fork game states for search, and engine quirks on obscure cards.
- **Option B — Playgroup-Scoped Custom Engine:** A playgroup's active Commander rotation is usually ~400–1,500 unique cards, not 30,000. A lean native engine (e.g., Rust or OCaml—sharing data structures or deck parsers with the existing OCaml goldfish sim!) would run orders of magnitude faster and support instant state snapshots, at the cost of implementing core Magic mechanics (stack, continuous effects, replacement effects) and maintaining a card compiler.

---

### 2.2 Legal-Action Enumeration vs. Free-Form Intent

Neither pure enumeration nor pure free-form intent works cleanly across all of MTG:

- **Pure Legal-Action Enumeration** (engine sends a flat numbered list of every legal move) guarantees 100% legality, *but explodes combinatorially*:
  - Declaring blockers for 7 creatures against 5 attackers can yield thousands of combinations.
  - Choosing which 6 of 14 dual/utility lands to tap produces hundreds of functionally identical mana actions.
  - Ordering 5 simultaneous triggered abilities or choosing `X` values creates huge branching lists.
- **Pure Free-Form Intent** (agent writes natural language like *"I cast Cyclonic Rift overloaded and hold up blue for Swan Song"*) is natural for LLMs, but brittle—requiring a lossy parser and multi-turn retry loops whenever an action is slightly illegal.

**Recommended Design — Hybrid Factored Action Protocol:**
1. **Enumerated Discrete Top-Level Actions:** For standard priority windows, the engine enumerates canonical high-level choices (`PASS`, `PLAY_LAND(card_id)`, `CAST_SPELL(card_id, alt_cost=...)`, `ACTIVATE(perm_id, ability_idx)`), paired with an **auto-mana solver** (with an optional `mana_constraint` like `leave_open: ["U", "U"]` or explicit manual tap override when precision matters).
2. **Structured Multi-Step Sub-Prompts (Engine-Driven Choice Machines):** Just like MTG Arena and XMage, once an agent chooses `CAST_SPELL(decimate)`, the engine drives follow-up structured prompts: choose modes → choose targets (from engine-filtered legal targets) → pay costs.
3. **Structured JSON Intents for Combinatorial Steps:** Combat declarations (`{attackers: [{id, defender}]}` or `{blocks: [{blocker, attacker}]}`), damage assignment, and trigger ordering accept compact JSON payloads validated deterministically by the engine. On a validation error, the engine returns a crisp rule-level reason (e.g., *"Creature c12 has summoning sickness"*), allowing up to `K=2` retries before falling back to a safe default (`PASS` / no attacks) and logging a blunder.

---

### 2.3 The Priority / Stack Loop

In 4-player Commander, priority follows **APNAP (Active Player, Non-Active Player)** turn order:

1. Active player receives priority at the start of a step/phase (after turn-based actions, SBAs, and APNAP-ordered triggers).
2. If a player takes an action (casts a spell, activates an ability), it goes on the stack and **that same player retains priority** (though in practice almost everyone passes immediately unless holding priority for a combo).
3. Priority rotates `Active → +1 → +2 → +3`. When all four players pass in succession:
   - If the stack is non-empty, the **top object resolves**, SBAs are checked (CR 704), waiting triggers are stacked in APNAP order, and the active player regains priority.
   - If the stack is empty, the game advances to the next step/phase.

**The Priority Explosion Problem:** A 10-turn, 4-player Commander game (~40 player turns) easily traverses **1,500–4,000+ raw priority checkpoints**. Calling an LLM at every checkpoint is completely unviable.

**Engine-Side Auto-Yield & Priority Compression:**
- **Zero-Choice Auto-Pass:** If a player's only legal action is `PASS` (no castable instants, no activatable non-mana abilities), the engine passes automatically in microseconds without waking the agent.
- **Standing Agent Yield Policies (like MTGO F6 / Arena Smart Stops):** An agent can attach lightweight predicates to its pass:
  - `yield_until: "my_next_turn"` (if holding nothing reactive)
  - `wake_on: ["targeted_by_opponent", "commander_cast", "board_wipe_on_stack", "combat_attacked_me"]`
  - `auto_choice: {"rhystic_study": "pay_if_mana_available_else_decline"}` — critical in Commander, where *Rhystic Study*, *Smothering Tithe*, and *Esper Sentinel* otherwise multiply prompts by 3–5×!
- **Shortcut Protocols:** For repeated optional loops (e.g., tapping/untapping combo pieces), the engine supports declaring an iteration count `N` rather than stepping 100 times through the priority loop.

---

### 2.4 Card-Text to Effect Parsing

There are **two distinct parsing problems** that must stay decoupled:

1. **Engine Execution (Card Text → Executable Rules Logic):**
   - If wrapping **XMage** or **Forge**, the engine already executes ~30,000 cards; no runtime text-to-code parsing is needed.
   - If building or extending a custom engine (or supporting brand-new spoiler/custom cards), follow MTG Arena's **GRP pattern** combined with Ling et al. (2016): build an **offline, LLM-assisted card compiler** that translates Scryfall Oracle text into a typed effect DSL/AST, compiles and runs unit + property tests against it *once when a deck is registered*, and caches the verified artifact. **Never compile card rules dynamically inside a live match.**

2. **Agent Comprehension (Card Text → Tactical Understanding):**
   - Even with a perfect rules engine, **never rely on an LLM's memorized knowledge of card names**. LLMs routinely hallucinate old wording, miss Oracle errata (e.g., *Companion* rules, *Phyrexian* creature types, *Cascade* rules updates), or mix up similarly named staples.
   - The engine/orchestrator must inject **authoritative Scryfall Oracle text** for every card visible to an agent—full text when a card first enters a visible zone (or via an `inspect_card(id)` tool), and a compact canonical summary on subsequent turns to save tokens.
   - **Offline Deck Primers:** Before a deck ever enters a match, run a one-time analysis pass over its 100-card list to generate a compact **Deck Pilot Guide** (game plan, key synergies, 2–3 card combo lines, tutor targets, mulligan criteria). Inject this into the agent's static system prompt so the agent doesn't have to rediscover its own deck's win conditions mid-turn.

---

### 2.5 Rules Lookup (Retrieval over the Comprehensive Rules)

An authoritative engine prevents *illegal* plays, so why do agents still need **Comprehensive Rules (CR)** lookup? Because good Magic requires **predicting what will happen *before* you commit your spell**:

- **Layers (CR 613):** *"If I play Dress Down with Magus of the Moon out, do my nonbasics stay Mountains?"* (Yes—Layer 4 type-changing happens before Layer 6 ability-removing!)
- **Stack & Resolution (CR 117, 405, 603):** *"If I kill Thassa's Oracle in response to its ETB trigger, do I stop them from winning?"* (No—the trigger still resolves and checks devotion ≤ library!)
- **Replacement Effects (CR 614–616):** *"Who decides whether Rest in Peace or a commander replacement effect applies?"*
- **Commander-Specific Rules (CR 903):** Commander tax applies to alternate costs (*Fierce Guardianship* excluded, *Morophon* / *Fist of Suns* included); commander damage is strictly combat damage; returning to the command zone from graveyard/exile is a state-based action (CR 903.9a), so death triggers *do* fire.

**CR Retrieval Architecture:**
- **Dual Index (Local, Offline, Zero-Latency):**
  1. **Official `MagicCompRules.txt`** parsed into a structured graph by rule number (`613.1`, `704.5`, `903.9`), preserving exact cross-references (`See rule 614.12`) and glossary definitions. Indexed with **hybrid search (BM25 + dense embeddings)** because exact Magic terminology (`"replacement effect"`, `"state-based action"`, `"enters the battlefield"`) strongly favors lexical matching.
  2. **Scryfall Card-Specific Rulings** (the official Gatherer rulings attached to each card). In practice, 80% of real rules questions are answered faster and more accurately by a card's 2-sentence Scryfall ruling than by raw CR legalese.
- **Two Retrieval Modes:**
  - **On-Demand Tool:** `lookup_rules(query)` and `get_card_rulings(card_names[])` callable during an agent's reasoning step (typically reserved for Tier-2 reasoning decisions).
  - **Proactive Engine Hints:** When the engine knows high-trap cards are in play (e.g., active Layer 4–6 continuous effects, replacement effects, *Humility*, *Blood Moon*, *Thassa's Oracle*), it can attach the relevant 2-line Scryfall ruling directly to the card's board entry.
- **Authority Rule & Bug Oracle:** CR lookup informs the agent's *strategy*, never overrides the engine. If an agent logs an expectation based on a CR rule that contradicts what the engine actually executes, flag it automatically as a potential **engine bug** or **agent misread** in post-game diagnostics.

### 2.6 OCaml & Jane Street-Style Event / RPC Server Design

Modeling the match coordinator as an **OCaml event/RPC server** inspired by Jane Street's trading and matching-engine architecture is a remarkably natural fit for Magic: The Gathering. A financial exchange matching engine and a 4-player MTG table share the same core invariants: one authoritative single-writer state machine, strict per-participant information barriers, deterministic event logs, and zero tolerance for illegal state transitions.

#### Why the Server-as-RPC-Listener Model Works
- **Server-driven turn & event loop:** The OCaml server acts as a stateful event/RPC listener. Four independent seat clients connect over local Unix sockets or TCP (via Jane Street `Async_rpc` + `Bin_prot` for native OCaml clients, plus a thin JSON-RPC / NDJSON or OpenAI-client bridge for external LLM adapters).
- **Pluggable seats:** Because the server only speaks a typed protocol (`DecisionRequest → ActionIntent`, `TalkWindow → SpeechOrSilent`), any seat can be backed by anything without touching server logic: a local model on the basement Spark, a Gemini API client, a deterministic heuristic baseline (or sibling OCaml goldfish policy), or a human player in a CLI.
- **RPC transport is *not* the latency bottleneck:** Local socket / `Async_rpc` round-trips take **<0.2 ms**. Even 2,000 messages in a game sum to **<0.4 seconds** of transport overhead. All real wall-clock latency comes from **LLM inference**, not server-agent communication (quantified in Section 4.5).

#### Jane Street Design Principles Applied Directly to Commander
1. **Make Illegal States Unrepresentable (Type-Safe Boundaries):**
   - Separate `Authoritative_state.t`, `Public_view.t`, and `Seat_view.t` as distinct opaque OCaml types so leaking an opponent's hidden hand across seats becomes a **compile-time type error**.
   - Represent turn phases, priority holders, factored legal choices, and `Non_binding_speech.t` vs. `Engine_action.t` as exhaustive variants—making it structurally impossible for table talk to mutate game state or for an agent to skip a required choice step.
2. **Single-Writer Deterministic Event Sourcing (`Sexp` + `Bin_prot`):**
   - Every state transition, RNG draw, and table-talk utterance is appended to a seeded, immutable `Event.t` log.
   - Replaying any game up to Event `#412` deterministically reproduces the exact board state—ideal for debugging blunders, A/B testing a prompt change from the same turn, and writing Jane Street-style **expect-test** (`ppx_expect`) golden transcripts for tricky interactions.
3. **Clean Module Boundary for the Rules Backend (`module type RULES_ENGINE`):**
   - **Near-Term Topology (Recommended):** The OCaml `Async` server owns the **event/RPC loop, hidden-info firewall, talk windows, Tier 0/1/2 model routing, event log, and pod analytics**, while delegating 30,000-card rules execution to a headless **XMage** or **Forge** sidecar behind an OCaml `RULES_ENGINE` interface.
   - **Long-Term Option (OCaml-Native Subset Engine):** Because the rules backend is abstracted behind a module signature, Aaron could later swap in a fast OCaml-native engine scoped to the playgroup's ~500–1,500 active cards—potentially modeling MTG's Layer 1–7 continuous effects as a reactive dependency DAG (conceptually aligned with Jane Street's `Incremental` library) and sharing deck/card parsers directly with the OCaml goldfish simulator.

---

## 3. Imperfect Information and Table Talk

### 3.1 Hidden Information & Per-Seat Information Sets

Commander is an **imperfect-information** game where every card instance carries visibility metadata (`visible_to: Set[SeatId]`):

- **Public Information (visible to all 4 seats):**
  - Face-up permanents on the battlefield (tapped status, counters, attachments, summoning sickness, controller vs. owner), graveyards, face-up exile, the stack, command zones (and cast counts / commander tax), life totals, commander damage matrix (`4×4`), poison/experience/energy counters, mana pools, **counts** of cards in each player's hand and library, and the public action + table-talk log.
- **Private Information (visible only to authorized seats):**
  - Each seat's own hand.
  - Cards privately revealed to a subset of seats (e.g., *Gitaxian Probe*, *Thoughtseize*, *Telepathy*, or cards looked at via Scry/Surveil/top-of-library peek effects).
  - Face-down permanents controlled by that seat (Morph, Disguise, Manifest, Cloak, Foretell).
  - Each seat's own private strategic scratchpad and deal/reputation ledger.
- **Unknown Information (visible to NO seat, engine-only):**
  - Library order (unless revealed), unpeeked face-down exiled cards (*Bomat Courier*, *Gonti* owned by others).

**Isolation Requirement:** Every seat runs in a completely separate agent session/context. No shared memory, no shared chain-of-thought, and no shared KV cache across seats—ensuring zero accidental telepathy between agents.

---

### 3.2 Keeping Deals Non-Binding

A defining feature of paper Commander is that **political deals are strictly non-binding**. The rules engine must **never** expose a `make_binding_truce()` mechanic or enforce promises.

Instead:
- A deal exists purely as natural-language statements in the public table-talk log (e.g., *"Seat 2, if you don't attack me with your commander this turn, I'll remove Seat 1's Smothering Tithe on my turn"*).
- Each agent maintains a **private Social & Reputation Ledger** inside its persistent state (compact structured JSON updated after talk/betrayal events):
  - `active_deals`: who promised what, to whom, and expiration condition.
  - `trust_scores`: per-opponent credibility score (drops sharply on broken deals, rises slowly on honored deals).
  - `threat_assessment`: per-opponent perceived danger (board presence + cards in hand + open mana + known combo proximity).
  - `grudges / recent_grievances`: who blew up my mana rock or broke a pact two turns ago.
- **Consequences are emergent, not enforced:** Breaking a deal to win on the spot is often correct; breaking a deal for marginal value on turn 4 causes the other two seats to stop dealing with you and focus removal on you for the rest of the game (and optionally across a multi-game playgroup session!).

---

### 3.3 Deception, Bluffing, and Persona Calibration

Commander table talk is rich with legitimate deception:
- **Bluffing interaction:** Holding up `{U}{U}` with two lands in hand and saying *"Are you sure you want to tap out for your commander right now?"*
- **Sandbagging & threat deflection:** Downplaying a seemingly innocuous artifact (*Altar of Dementia*) while loudly warning the table about the player with a huge creature board.
- **Selective honesty & feigned weakness:** *"I'm totally mana-screwed, please swing at Seat 3."*

**Three LLM-Specific Failure Modes to Design Around:**
1. **Default Assistant Sycophancy / Hyper-Honesty:** Standard RLHF-trained LLMs are reluctant to bluff, hold grudges, or backstab unless explicitly framed inside a competitive game context with permission to bluff and pursue victory.
2. **Hallucinated Bluffs:** An agent casually claiming *"I have a Counterspell"* while piloting a mono-Green deck, or forgetting its own lie next turn. Mitigation: require agents to record intended bluffs in their private scratchpad (`private_thought` → `public_utterance`), grounded in their actual color identity and open mana.
3. **Hyper-Rational Homogeneity:** If all four agents share the exact same prompt and model, politics becomes weirdly sterile or identical across runs. Introducing **Playgroup Persona Cards** (e.g., *The Deal-Maker*, *The Spiteful Grudge-Holder*, *The Quiet Combo Spike*, *The Aggro Table-Police*) lets Aaron approximate his actual playgroup's social meta—and lets you run ablations comparing "pure spike table" vs. "our Friday night pod."

---

### 3.4 Turn-Structured Table Talk Channel

Allowing four LLMs to chat asynchronously at any time creates runaway token loops, race conditions, and awkward chatter. Instead, table talk should operate as a **gated, turn-structured protocol** synchronized with the rules engine:

- **Public Broadcast by Default:** All talk goes to the shared table log (mirroring real Commander etiquette where secret whispers are usually discouraged; private whispers can be an optional experimental toggle).
- **Bounded Talk Windows (Event-Driven, Not Every Priority Pass):**
  1. **Start-of-Turn / Pre-Combat Window:** Active player may make one brief table statement (pitching a target, announcing threat assessment, or staying `SILENT`); opponents get at most one quick reply each in turn order.
  2. **Declare-Attackers Bargaining Window:** Before locking in attackers, the active player may optionally float a conditional offer or threat (*"I'm eyeing Seat 2 unless someone deals with Seat 3's enchantment"*), triggering at most one round of concise replies before attackers are committed.
  3. **High-Leverage Stack Window:** Triggered only when a significant spell/ability goes on the stack (board wipe, commander cast, win-con, high-MV spell, or explicit `CALL_TABLE_TALK` flag from the caster/responder). Lets players coordinate who spends countermagic or removal (*"I have exile for that if someone saves my board"*).
- **Silent-by-Default & Length Caps:**
  - Agents are explicitly encouraged to emit `SILENT` whenever talk adds no strategic value.
  - Utterances are hard-capped (e.g., ≤ 2–3 sentences / ~60 tokens) so the table log stays punchy, affordable, and genuinely fun for Aaron's playgroup to read afterward.
- **CICERO-Inspired Intent Grounding:** Whenever an agent speaks in a talk window, its structured output separates:
  - `private_plan` (what it actually intends to do—hidden from other seats)
  - `public_speech` (what it says aloud, or `null` for silence)
  - `ledger_update` (deals proposed/accepted/broken)
  This keeps dialogue strategically coherent with actions—and makes intentional deception measurable rather than accidental.

---

## 4. A Faster-Than-Real-Time Loop

A real paper Commander game takes **60–120 minutes** (~10 full turn cycles, ~40 player-turns). To be genuinely useful alongside the OCaml goldfish simulator, we want two operating speeds:
- **Single-game inspection speed:** A full 4-player game in **30–120 seconds** (30×–120× faster than real time).
- **Batch playgroup testing throughput:** **20–100+ full games per hour** to estimate win-rate shifts, turn-of-win distributions, and deck matchups with statistical signal.

| Component | Bottleneck in Naive Design | Faster-Than-Real-Time Mechanism | Expected Impact |
| :--- | :--- | :--- | :--- |
| **Rules Engine** | GUI waits, animations, network RPCs, unoptimized state dumps | Headless in-process/local engine, zero sleeps, binary/delta state diffs | < 1 ms per engine transition |
| **Priority Checkpoints** | 1,500–4,000+ priority prompts per game | Tier-0 engine auto-pass, auto-mana solver, standing yield rules (`Rhystic Study`, F6) | Cuts LLM calls by **80–90%** (down to ~150–300 calls/game) |
| **Model Inference** | Calling a slow frontier reasoning model for every land drop & chump block | **3-tier model routing** (Tier-0 engine → Tier-1 small/fast model → Tier-2 frontier reasoner) | **5×–15×** latency & cost reduction |
| **Prompt Size** | Re-sending full Oracle texts & entire game history every turn | **Static prefix caching** (system + deck primer + persona) + delta board updates + rolling turn summaries | **70–85%** input token cache hit rate |
| **Concurrency** | Sequential single-game execution | **Parallel game pool** (16–64 pods running concurrently over shared batched inference) | **16×–64×** aggregate games/hour |
| **Stalls & Loops** | Infinite combos, reasoning spirals, endless table chatter | Per-decision token/time budgets, CR 729 loop hash detector, strict talk caps | Eliminates tail-latency blowups |

### 4.1 Tiered Model Routing (The Core Speed Lever)

Not every Magic decision needs deep reasoning:

- **Tier 0 — Deterministic Engine (~80–85% of checkpoints | <1 ms | $0):**
  - No legal actions other than `PASS`, forced single-target triggers, routine mana tapping, standing conditional auto-yields, obvious non-interactive upkeep/draw steps.
- **Tier 1 — Fast/Cheap Small Model (~10–15% of checkpoints | ~100–300 ms):**
  - Local 7B–14B model (via vLLM/SGLang with continuous batching) or ultra-fast mini/flash API model.
  - Handles routine plays: playing a land on curve, casting ramp on turn 2, straightforward attacks/blocks, passing on non-threatening spells, deciding `SILENT` in minor talk windows.
  - Includes an explicit **`ESCALATE` escape hatch**: if the small model detects a combo line, lethal math, or complex stack, it hands off to Tier 2.
- **Tier 2 — Frontier Reasoning Model (~3–5% of checkpoints | ~1–3 s):**
  - Triggered deterministically on high-leverage moments: **mulligans**, **tutoring** (*Demonic Tutor*, *Chord of Calling*), **stack depth ≥ 2**, **board wipes**, **lethal/commander-damage threat on board**, **political bargaining windows**, or Tier-1 escalation.

### 4.2 Caching & Context Compression

- **Prefix-Stable Prompt Layout:** Structure every agent's prompt so the immutable prefix (`[System Rules Protocol] + [Persona] + [Static 100-Card Deck Primer & Oracle Glossary]`) never changes mid-game, maximizing KV-cache reuse both in local serving engines and commercial prompt-caching APIs.
- **Delta State & Rolling Summaries:** Maintain a compact current-board snapshot (card IDs + dynamic state, referring back to already-seen Oracle texts) plus a compressed rolling summary of turns `1..T-2`, keeping full turn detail only for the last 1–2 turn cycles.
- **Offline Memoization:** Pre-cache Scryfall Oracle texts, Scryfall rulings, CR embeddings, and per-deck pilot primers once per decklist—zero external network calls inside the simulation loop.

### 4.3 Parallelism & Speculative Execution

- **Across-Game Parallelism (Primary Multiplier):** While turns *within* a single Commander game are mostly sequential, evaluating a playgroup pod (or testing a deck tweak) requires running 20–100 games anyway. Running 32 games concurrently with async I/O and batched inference keeps GPUs or API rate limits saturated—turning a 90-second single game into **~20 full games/minute**.
- **Within-Game Parallelism (Secondary Wins):**
  - Simultaneous decisions: opening-hand mulligans, secret votes (*Expropriate*, *Tivit*), and simultaneous talk-window responses can run across all 4 seats in parallel.
  - Speculative pre-evaluation: while the active player is thinking in main phase, idle opponents can cheaply pre-compute their Tier-1 standing yield mask for the upcoming step.

### 4.4 Time & Token Budgets

- Hard caps per decision (e.g., Tier-1 max 256 output tokens / 2s timeout; Tier-2 max 1,500 thinking+output tokens / 12s timeout) with graceful fallback (`PASS` or Tier-1 move).
- Hard caps per game: max turn limit (e.g., turn 20 → draw/tiebreak evaluation) and **state-hash loop detection** to stop Turing-complete or accidental non-terminating loops cleanly.

### 4.5 Concrete Inference Stack & Latency Reality Check (Aaron's Hardware & Subscriptions)

A natural worry with an RPC-based multi-agent simulator is: *"Can agents even communicate and think fast enough to beat real time?"* The honest answer is **no** if you send every priority pass to a slow frontier reasoning model (1,500 calls × 3 s ≈ 75 minutes, *slower* than paper Magic)—but **yes, comfortably faster than real time** once you pair Tier-0 engine auto-pass with Aaron's exact inference sources:

#### Audit of Aaron's Three Available Inference Sources

| Source | Programmatic Access Reality | Practical Role in This Simulator |
| :--- | :--- | :--- |
| **64 GB Basement NVIDIA RTX Spark** *(N1X / GB10 Grace Blackwell OEM, Windows 11 ARM64, 64 GB unified LPDDR5X, ~273–300 GB/s, CUDA 12.1 / sm_121, native NVFP4)* | **Full local control, $0 marginal cost** via **native Windows 11 ARM64 `llama-server.exe`** (NVIDIA's official RTX Spark Windows recipe; port `8080`, OpenAI `/v1/chat/completions`). Do **not** use WSL2 on 64 GB (half-RAM cap, no CUDA managed-memory migration). | **The Workhorse (Tier-1 + Bulk Overnight Pods).** Start with **Inkling 2 Mini NVFP4** (`ggml-org/Inkling-2-Mini-GGUF`, 17.63 GB, `--parallel 4 --kv-unified`) or **Qwen4-35B-A3B `UD-Q4_K_XL`** (`unsloth/Qwen4-35B-A3B-GGUF`, 36.24 GB, `--parallel 2`, load one model at a time). Supports grammar-constrained JSON (`json_schema.schema` wrapper per llama.cpp `#31616`). |
| **Google AI Ultra Subscription** | Consumer web/app plan is not a headless API, **but Ultra bundles claimable monthly Google Cloud / Gemini API credits** (claimed via Google AI Studio, e.g., $100/mo—verify exact current claim flow & caps in AI Studio) plus higher developer CLI quotas. | **Tier-2 Strategic Escalation + Offline Tasks.** Use official Gemini API (backed by claimed monthly credits + context caching) for hard decisions (~15–20% of prompts: mulligans, tutors, stack wars, key politics), offline Deck Pilot Primers, and post-game highlight reels. |
| **X Premium Subscription** | **Does NOT include xAI / Grok API access or credits.** Consumer Grok uses a separate weekly app pool; programmatic xAI API (`console.x.ai`) requires separate pay-as-you-go billing. | **Not usable for automated agent seats** without paying separately for xAI API billing. Useful only manually (e.g., pasting a transcript into Grok web for analysis). |

#### Why Native `llama.cpp` + Sparse MoE Models Are the Sweet Spot on a 64 GB Windows 11 RTX Spark
Because LLM token generation is **memory-bandwidth bound** (~273–300 GB/s unified LPDDR5X shared with Windows 11), model selection and runtime choice matter enormously (see [SPARK-MORNING-CHECKLIST.md](./SPARK-MORNING-CHECKLIST.md) for exact PowerShell install & test commands):
- **Avoid large dense models and >40 GB checkpoints:** Dense 70B models stall at ~5–7 tok/s, and Qwen4-35B-A3B's 44 GiB NVFP4 safetensors checkpoint leaves too little room for Windows + KV cache on 64 GB.
- **Primary recommendation — Inkling 2 Mini NVFP4 (`ggml-org/Inkling-2-Mini-GGUF`, 17.63 GB):** Looped MoE (26.4B total / 3.4B active / ~5.4B effective). Fits easily with ~35+ GB left for Windows and `--parallel 4 --kv-unified --ctx-size 32768`.
- **Secondary option — Qwen4-35B-A3B `UD-Q4_K_XL` (`unsloth/Qwen4-35B-A3B-GGUF`, 36.24 GB):** Note there is no "Qwen 4 34B"; Qwen4-35B-A3B (released 4 Dec 2026) is 35B main / 3B active + 20B n-gram embeddings. Tight fit on 64 GB (`--parallel 2 --ctx-size 16384`), load one model at a time.
- **Critical `llama-server.exe` protocol details (baked into our OCaml `Openai_agent`):** Always pass the full OpenAI `{"type":"json_schema","json_schema":{"name":"...","schema":{...}}}` wrapper (the shorter form is ignored per `llama.cpp` `#31616`), and default `reasoning_effort` to `"off"` (Tier-1) / `"low"` (Tier-2) to avoid runaway thinking traces.

#### Realistic Wall-Clock Math (Single Game vs. Overnight Batch)
Assuming Tier-0 auto-pass + standing yields compress a 4-player game to **~200 meaningful LLM decisions** (~160 Tier-1 local + ~40 Tier-2 Gemini API):
- **RPC + OCaml Server + Rules Engine:** ~2,000 events × <1 ms ≈ **<2 seconds total** (completely negligible).
- **160 Tier-1 decisions on Spark 64 GB** (Qwen3-30B/35B-A3B MoE, cached prefix, ~60–100 output tokens @ ~80–100 tok/s): **~1.0–1.5 s each → ~2.5–3.5 minutes**.
- **40 Tier-2 decisions on Gemini Flash/Pro API** (cached prefix, ~2–3 s each): **~1.5–2 minutes** (or **$0 / slightly faster** if running 100% local on the Spark).
- **Single-Game Wall Clock:** **~4–5.5 minutes** for a full 4-player Commander game (**~15×–25× faster than a 90-minute paper game**).
- **Parallel Overnight Batches (8–16 concurrent pods against `vLLM` continuous batching on the Spark):** Batching amortizes weight reads across concurrent games, pushing aggregate Spark throughput to **~350–450+ tok/s** → roughly **12–25+ full 4-player Commander games per hour** (100+ games overnight in the basement for essentially electricity cost, or hybrid-boosted within the monthly Ultra API credit budget).

---

## 5. Open Questions and Risks

| Risk / Question | Severity | Why It Matters | Possible Mitigation |
| :--- | :--- | :--- | :--- |
| **1. Engine Choice: Wrap XMage/Forge vs. Build Scoped Engine** | **High** | XMage/Forge give ~30k cards immediately, but carry heavy JVM RAM per parallel game, occasional Commander/layer bugs, and awkward programmatic interfaces. Building a custom engine risks years of edge-case maintenance (*Humility*, *Panglacial Wurm*, layers). | Spike Aaron's actual 4–8 playgroup decklists in both XMage (via `mage-bench`'s MCP patterns) and Forge headless first to measure exact coverage and RAM/game before deciding. |
| **2. LLM Tactical Ceiling on Combos & Complex Combat** | **High** | Even frontier LLMs still blunder complex combat math (first strike + trample + deathtouch), miss multi-card infinite lines, or pick suboptimal tutor targets (consistent with `mage-bench` and Hearthstone LLM findings). | Pair agents with offline **Deck Pilot Primers** explicitly documenting the deck's combo lines & tutor trees, plus an optional deterministic **combat-math / lethal-check calculator tool**. |
| **3. Combinatorial Action Friction (Mana Tapping & Triggers)** | **Medium-High** | Bad auto-tappers can lose games (tapping your last blue source before holding up *Counterspell*); raw manual tapping explodes token counts. | Auto-mana solver that accepts explicit color-hold constraints (`keep_open: ["U", "U"]`), falling back to manual tap only when requested. |
| **4. Paper Shortcuts vs. Strict Stack Spam** | **Medium-High** | Cards like *Rhystic Study*, *Smothering Tithe*, *Soul Warden*, and fetchlands generate dozens of trivial triggers per turn that paper players resolve with a nod. | Standing per-card auto-response policies set by agents + engine shortcutting for deterministic loops. |
| **5. Political Authenticity vs. Degenerate Table Dynamics** | **Medium-High** | Agents may be too polite/honest (no bluffing), too chatty (burning tokens on trivial swings), or fall into repetitive kingmaking/pile-on loops that don't reflect Aaron's real pod. | Tunable persona cards, `SILENT`-by-default prompting, CICERO-style private-plan grounding, and human playgroup review of early game transcripts. |
| **6. Confounding Deck Strength with Pilot/Model Strength** | **Medium** | If Deck A wins 45% of games, is Deck A stronger, or did its agent/persona just pilot better or sit in Seat 0 (first-player advantage)? | Experimental hygiene: rotate **seat order**, **model/persona assignments**, and **seeded shuffles** across batch runs; track pilot blunder rates separately from deck win rates. |
| **7. Cost, Credit Caps & Local Memory Pressure** | **Medium** | Running 100 games unthrottled against paid APIs can blow past Google AI Ultra's monthly claimable credits into pay-as-you-go overage; running JVM engines + vLLM on the same 64 GB Spark can squeeze KV-cache RAM. | Default bulk batches to **100% local MoE on the Spark** (with strict credit-budget circuit breakers on Tier-2 Gemini API escalation), and run the OCaml + rules sidecar on a separate LAN machine if Spark memory gets tight. |
| **8. CR / Rulings Retrieval Misleading the Agent** | **Low-Medium** | RAG can retrieve an adjacent or superseded rule subsection, giving an agent high confidence in a wrong prediction. | Prioritize card-specific **Scryfall Rulings** first, pin `MagicCompRules.txt` to the current release date, and include cross-referenced subsections automatically. |

### Open Design Questions to Resolve with Aaron
1. **Primary Goal:** Is this mainly for **quantitative deck/pod balancing** (needing 50–100+ fast games per matchup, like a multiplayer sibling to the OCaml goldfish sim), or **qualitative playtesting & entertainment** (watching 3–5 richly narrated political games of the playgroup's decks)? The answer heavily steers the speed-vs-fidelity and local-vs-frontier model budget.
2. **Card Pool Scope:** Does it need to handle arbitrary EDHREC/Brewed decks immediately (strongly favoring wrapping XMage or Forge), or only a curated playgroup pool of ~8–16 decks?
3. **Human-in-the-Loop Mode:** Should Aaron be able to sit in Seat 0 and play against 3 AI versions of his friends' decks, or is it purely autonomous 4-AI simulation?
4. **Cross-Game Memory:** Should grudges and deal reputations reset every game, or optionally carry over across a "Friday night 4-game session"?

---

## 6. Suggested Phased Roadmap (Concept Only)

### Phase 0 — Feasibility Spike & Engine Bake-Off
- **Objective:** De-risk the biggest architectural unknowns (rules engine choice, Spark MoE tok/s, and Gemini Ultra API credit setup).
- **Concept Deliverables:**
  - Audit Aaron's 4–8 primary playgroup Commander decklists for card coverage and weird mechanics (layers, replacement effects, infinite combos, *Rhystic Study*-style triggers).
  - Evaluate **XMage** (studying `mage-bench`'s MCP bridge architecture) vs. **Forge** headless (`forge sim`) as a sidecar behind an OCaml `RULES_ENGINE` boundary.
  - Benchmark a candidate sparse MoE model (e.g., Qwen3-30B/35B-A3B NVFP4) under `vLLM` on the **64 GB Spark** with prefix caching + constrained JSON output, and verify Google AI Studio monthly credit claiming for Tier-2 Gemini calls.
- **Exit Criteria:** Chosen engine sidecar with ≥98% card coverage on the playgroup's decks, confirmed local Spark throughput (≥60 tok/s single-stream, batched scaling verified), and a typed OCaml RPC protocol draft.

### Phase 1 — Silent 4-Player MVP (OCaml Event/RPC Server + Real Rules)
- **Objective:** Four isolated agents connected over the OCaml `Async_rpc` / socket server play complete, rules-legal 4-player Commander games from mulligan to victory.
- **Concept Deliverables:**
  - Single-writer OCaml `Async` match server with type-safe `Seat_view.t` projection, seeded PRNG, and `Sexp`-serializable deterministic event log (replayable + expect-testable).
  - Hybrid factored action protocol + engine auto-pass and auto-mana solver.
  - Exact Scryfall Oracle text injection (zero reliance on memorized card text) + local Spark model driving all 4 seats via constrained JSON decoding.
  - Human-readable game log / turn-by-turn replay transcript for Aaron's playgroup to inspect.
- **Exit Criteria:** 10 consecutive full 4-player Commander games finish cleanly without engine crashes, illegal-action deadlocks, or hidden-information leaks.

### Phase 2 — Tactical Competence, Deck Primers & CR Lookup
- **Objective:** Lift agents from "legally playing cards" to "actually piloting their decks coherently."
- **Concept Deliverables:**
  - Offline **Deck Pilot Primer** generator (identifies each deck's game plan, synergies, combo lines, and tutor targets once per decklist).
  - Local hybrid-search **Scryfall Rulings + Comprehensive Rules (CR)** retrieval tool, plus proactive ruling hints for complex board states.
  - Optional deterministic combat-math / lethal-check helper tool and post-game **blunder audit** report.
- **Exit Criteria:** Playgroup members reviewing transcripts agree the agents execute their decks' core game plans and avoid glaring rules misunderstandings.

### Phase 3 — Table Talk, Non-Binding Politics & Playgroup Personas
- **Objective:** Bring Commander's social layer to life without turning games into verbose chatrooms.
- **Concept Deliverables:**
  - Turn-structured public talk channel (start-of-turn, declare-attackers bargaining, high-leverage stack windows) with `SILENT`-by-default and concise length caps.
  - Private per-seat **Social & Reputation Ledger** (active promises, trust scores, threat rankings, grudges) + CICERO-style `private_plan` / `public_speech` separation.
  - Configurable **Playgroup Persona Profiles** reflecting different playstyles (politician, combo spike, grudge-holder, table-police).
- **Exit Criteria:** Emergent alliances, credible bluffs, occasional strategic betrayals, and political threat shifting visible in game logs—with table talk adding <25% overhead to total runtime.

### Phase 4 — Faster-Than-Real-Time Scaling & Batch Analytics
- **Objective:** Achieve playgroup-scale simulation throughput comparable in analytical utility to the OCaml goldfish simulator.
- **Concept Deliverables:**
  - **Tier 0 / 1 / 2 model routing** (auto-yields + small/local model for routine turns + frontier model for hard decisions/politics).
  - Prefix-stable prompt caching, delta board state encoding, and standing trigger policies (*Rhystic Study*, *Smothering Tithe*).
  - **Parallel game runner** (16–64 concurrent pods) with seat-order and model/persona rotation.
  - Pod analytics dashboard/report: win rates by deck & seat order, turn-of-win histograms (directly comparable against the OCaml goldfish simulator's solo clock!), archenemy/damage-taken metrics, and deal-betrayal stats.
- **Exit Criteria:** Single game completes in <2 minutes wall-clock; 50-game rotated pod sweep completes in under an hour within target token/compute budget.

### Phase 5 — Playgroup Utility & Interactive Extensions
- **Objective:** Make the simulator a regular companion tool for Aaron's group.
- **Concept Deliverables:**
  - **Deck-Diff A/B Testing:** Swap 5 cards in one deck, run paired seeded pods against the same 3 opponents, compare win rates and survival curves.
  - **Human Drop-In Seat:** Let Aaron (or any playgroup member) take Seat 0 against 3 AI agents piloting the rest of the pod—including live table talk.
  - **Post-Game Highlight Reel:** Auto-generated 1-paragraph "story of the game" summarizing key turning points, alliances, and betrayals for the playgroup chat.

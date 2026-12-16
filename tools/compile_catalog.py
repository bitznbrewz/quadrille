#!/usr/bin/env python3
"""Scryfall -> edh-sim Card.t S-expression compiler & RTX Spark (Flare) benchmark.

Zero external Python dependencies (stdlib only). Configured by default for
`sparky` (Windows 11 ARM64 RTX Spark N1X) running native NVIDIA Flare v0.7.3
serving `inkling-2-mini` at http://192.168.1.179:8000/v1.

Key design:
  1. Deterministic extraction from Scryfall JSON handles mana_cost, cmc,
     supertypes, card_types, subtypes, power/toughness, and obvious land/haste
     keywords so the LLM never hallucinates card stats.
  2. Local LLM on `sparky` only classifies oracle_text into edh-sim's tagged
     Ability DSL, returning strict JSON (`response_format: json_object`) with a
     constant system prompt to maximize Flare's built-in prefix caching.
  3. Emits canonical S-expressions parseable directly by OCaml's Card.t_of_sexp
     and verifiable with `dune exec quadrille -- goldfish validate-catalog <out.sexp>`.

Examples:
  # 1. Benchmark inkling-2-mini on sparky across 12 Commander cards
  python3 tools/compile_catalog.py --benchmark --out /tmp/bench_inkling.sexp

  # 2. Compile unknown cards from a decklist via Scryfall API + sparky
  python3 tools/compile_catalog.py --deck decks/my_deck.txt --out custom_catalog.sexp

  # 3. Batch-compile a Scryfall oracle-cards.json bulk file (Commander-legal)
  python3 tools/compile_catalog.py --scryfall-bulk oracle-cards.json \
    --limit 500 --concurrency 16 --out scryfall_500.sexp
"""

from __future__ import annotations

import argparse
import concurrent.futures
import gzip
import json
import re
import sys
import time
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path
from typing import Any

SYSTEM_PROMPT = """You classify Magic: The Gathering Commander cards for a fast OCaml goldfish simulator.
Given a card's name, type line, mana cost, and oracle text, return ONLY a JSON object with a single key "abilities" containing a list of structured ability objects from the schema below.

Allowed ability objects:
1. {"kind": "mana_producer", "produces": "W"|"U"|"B"|"R"|"G"|"C"|"Any"|"G/U"|..., "amount": <int>}
   - Use for lands, mana rocks, mana dorks, rituals, or reliable Treasure engines (e.g. Smothering Tithe -> Any, amount:2; Dockside/Goldspan -> Any, amount:2; Sol Ring -> C, amount:2).
   - For fetchlands (lands that sacrifice to search for a land), use mana_producer (produces:"Any", amount:1), plus enters_tapped if the fetched land enters tapped. Do NOT use "ramp" for fetchlands.
2. {"kind": "ramp", "lands_fetched": <int>, "tapped": <bool>, "basic_only": <bool>, "to_hand": <int>}
   - Use ONLY for nonland spells/permanents that put additional lands from your library onto the battlefield (e.g., Cultivate -> lands_fetched:1, tapped:true, basic_only:true, to_hand:1; Nature's Lore / Three Visits / Farseek / Skyshroud Claim -> basic_only:false because they do not say "basic").
3. {"kind": "card_draw", "amount": <int>}
   - Use for direct card draw, cantrips, impulse draw, top-of-library play engines (e.g. Bolas's Citadel -> 3), or repeatable draw engines (e.g. Rhystic Study -> 2, Night's Whisper -> 2, Ponder -> 1).
4. {"kind": "tutor", "target": "any"|"land"|"creature"|"artifact"|"instant_or_sorcery"|"mana_rock", "to_hand": <bool>}
   - Use for non-ramp tutors (Demonic Tutor -> any, to_hand:true; Vampiric Tutor -> any, to_hand:false; Worldly Tutor -> creature, to_hand:false).
5. {"kind": "interaction", "interaction_kind": "counterspell"|"removal"|"board_wipe"|"protection"}
   - Use for counterspells, single-target removal (including destroy/exile/bounce/shuffle-into-library like Chaos Warp or Cyclonic Rift), board wipes, or protection/redirection spells (Heroic Intervention, Deflecting Swat, Teferi's Protection).
6. {"kind": "extra_land_drop", "amount": <int>}
   - Use for permanents granting additional land plays per turn (Exploration -> 1, Azusa -> 2, Aesi -> 1).
7. {"kind": "landfall_draw", "amount": <int>}
   - Use for permanents that draw a card whenever a land enters under your control (Aesi -> 1, Tatyova -> 1).
8. {"kind": "enters_tapped"}
   - Use if the permanent enters the battlefield tapped unconditionally (or usually tapped in early turns).
9. {"kind": "haste"}
   - Use if the creature has Haste.

Rules:
- Output ONLY valid JSON: {"abilities": [...]}. No markdown fences, no commentary.
- If a card has no relevant goldfishing abilities (e.g., vanilla beatstick), return {"abilities": []}.
- Do NOT invent abilities not supported by the oracle text.
"""

COLOR_MAP = {
    "W": "White",
    "U": "Blue",
    "B": "Black",
    "R": "Red",
    "G": "Green",
}

VALID_SUPERTYPES = {"Basic", "Legendary", "Snow"}
VALID_CARD_TYPES = {
    "Land",
    "Creature",
    "Artifact",
    "Enchantment",
    "Instant",
    "Sorcery",
    "Planeswalker",
    "Battle",
}


# === S-expression formatting matching Core's Card.t_of_sexp ===

def sexp_atom(s: str) -> str:
    if not s or any(ch.isspace() or ch in '()"\\;' for ch in s):
        escaped = s.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n")
        return f'"{escaped}"'
    return s


def parse_mana_cost(mana_cost_str: str) -> dict[str, int]:
    cost = {
        "generic": 0,
        "white": 0,
        "blue": 0,
        "black": 0,
        "red": 0,
        "green": 0,
        "colorless": 0,
    }
    for sym in re.findall(r"\{([^}]+)\}", mana_cost_str or ""):
        u = sym.upper()
        if u.isdigit():
            cost["generic"] += int(u)
        elif u == "W":
            cost["white"] += 1
        elif u == "U":
            cost["blue"] += 1
        elif u == "B":
            cost["black"] += 1
        elif u == "R":
            cost["red"] += 1
        elif u == "G":
            cost["green"] += 1
        elif u == "C":
            cost["colorless"] += 1
        elif "/" in u:
            # Hybrid/Phyrexian simplified to generic or first color pip
            parts = u.split("/")
            if parts[0] in COLOR_MAP:
                key = COLOR_MAP[parts[0]].lower()
                cost[key] += 1
            elif parts[0].isdigit():
                cost["generic"] += int(parts[0])
    return cost


def parse_type_line(type_line: str) -> tuple[list[str], list[str], list[str]]:
    # For DFCs / split cards, use the front face
    front = type_line.split("//")[0].strip()
    if "—" in front:
        left, right = front.split("—", 1)
        subtypes = [w for w in right.strip().split() if w]
    elif " - " in front:
        left, right = front.split(" - ", 1)
        subtypes = [w for w in right.strip().split() if w]
    else:
        left, subtypes = front, []
    words = [w.strip() for w in left.split() if w.strip()]
    supertypes = [w for w in words if w in VALID_SUPERTYPES]
    card_types = [w for w in words if w in VALID_CARD_TYPES]
    if not card_types:
        card_types = ["Sorcery"]
    return supertypes, card_types, subtypes


def parse_pt(val: Any) -> int | None:
    if val is None:
        return None
    s = str(val).strip()
    return int(s) if re.fullmatch(r"-?\d+", s) else None


def production_to_sexp(prod: str) -> str | None:
    p = prod.strip().upper()
    if p == "ANY":
        return "Any_color"
    if p == "C":
        return "Colorless"
    parts = [x.strip() for x in p.split("/") if x.strip()]
    cols = [COLOR_MAP[x] for x in parts if x in COLOR_MAP]
    if not cols:
        return None
    if len(cols) == 1:
        return f"(Fixed {cols[0]})"
    return f"(Choice ({' '.join(cols)}))"


def safe_int(val: Any, default: int) -> int:
    if val is None:
        return default
    try:
        return int(val)
    except (TypeError, ValueError):
        return default


def ability_to_sexp(ab: dict[str, Any]) -> str | None:
    if not isinstance(ab, dict):
        return None
    kind = str(ab.get("kind", "")).strip().lower()
    if kind == "mana_producer":
        prod_sexp = production_to_sexp(str(ab.get("produces") or "C"))
        amt = max(1, safe_int(ab.get("amount"), 1))
        if not prod_sexp:
            return None
        return f"(Mana_producer (produces {prod_sexp}) (amount {amt}))"
    if kind == "ramp":
        lf = max(0, safe_int(ab.get("lands_fetched"), 1))
        tapped = "true" if bool(ab.get("tapped", True)) else "false"
        basic_only = "true" if bool(ab.get("basic_only", True)) else "false"
        to_hand = max(0, safe_int(ab.get("to_hand"), 0))
        return (
            f"(Ramp (lands_fetched {lf}) (tapped {tapped}) "
            f"(basic_only {basic_only}) (to_hand {to_hand}))"
        )
    if kind == "card_draw":
        amt = max(1, safe_int(ab.get("amount"), 1))
        return f"(Card_draw {amt})"
    if kind == "tutor":
        tmap = {
            "any": "Any",
            "land": "Land",
            "creature": "Creature",
            "artifact": "Artifact",
            "instant_or_sorcery": "Instant_or_sorcery",
            "mana_rock": "Mana_rock",
        }
        tgt = tmap.get(str(ab.get("target") or "any").lower(), "Any")
        to_hand = "true" if bool(ab.get("to_hand", True)) else "false"
        return f"(Tutor (target {tgt}) (to_hand {to_hand}))"
    if kind == "interaction":
        imap = {
            "counterspell": "Counterspell",
            "removal": "Removal",
            "board_wipe": "Board_wipe",
            "protection": "Protection",
        }
        ik = imap.get(str(ab.get("interaction_kind") or "").lower())
        if not ik:
            return None
        return f"(Interaction {ik})"
    if kind == "extra_land_drop":
        return f"(Extra_land_drop {max(1, safe_int(ab.get('amount'), 1))})"
    if kind == "landfall_draw":
        return f"(Landfall_draw {max(1, safe_int(ab.get('amount'), 1))})"
    if kind == "enters_tapped":
        return "Enters_tapped"
    if kind == "enters_tapped_after":
        return f"(Enters_tapped_after {safe_int(ab.get('count'), 2)})"
    if kind == "enters_tapped_unless_reveal":
        types = ab.get("types")
        if not isinstance(types, list) or not types or not all(isinstance(t, str) for t in types):
            return None
        return f"(Enters_tapped_unless_reveal ({' '.join(map(sexp_atom, types))}))"
    if kind == "return_land_on_entry":
        return "Return_land_on_entry"
    if kind == "haste":
        return "Haste"
    return None


def dual_land_abilities(name: str, oracle: str) -> list[dict[str, Any]] | None:
    """Recognize complete fast, reveal, and bounce land templates.

    Older printings use the card name, "enters the battlefield", and
    "to your mana pool". Ignore reminder text but retain any extra rules.
    """
    text = " ".join(re.sub(r"\([^()]*\)", " ", oracle).split())
    name = name.split("//")[0].strip()
    subject = r"[Tt]his land"
    if name:
        subject = rf"(?:{subject}|{re.escape(name)})"
    enters = rf"{subject} enters(?: the battlefield)?"
    mana = r"\{T\}: Add \{([WUBRG])\} or \{([WUBRG])\}(?: to your mana pool)?\."
    land_type = r"(Plains|Island|Swamp|Mountain|Forest)"
    fast = re.fullmatch(
        rf"{enters} tapped unless you control two or fewer other lands\. {mana}", text
    )
    if fast:
        return [
            {"kind": "enters_tapped_after", "count": 2},
            {"kind": "mana_producer", "produces": "/".join(fast.groups()), "amount": 1},
        ]
    reveal = re.fullmatch(
        rf"As {enters}, you may reveal an? {land_type} or {land_type} card from your hand\. "
        rf"If you don['’]t, {enters} tapped\. {mana}", text
    )
    if reveal:
        return [
            {"kind": "enters_tapped_unless_reveal", "types": list(reveal.groups()[:2])},
            {"kind": "mana_producer", "produces": "/".join(reveal.groups()[2:]), "amount": 1},
        ]
    bounce = re.fullmatch(
        rf"{enters} tapped\. When {enters}, return a land you control to its owner['’]s hand\. "
        r"\{T\}: Add \{([WUBRG])\}\{([WUBRG])\}(?: to your mana pool)?\.", text
    )
    if bounce and bounce[1] != bounce[2]:
        return [
            {"kind": "enters_tapped"},
            {"kind": "return_land_on_entry"},
            {"kind": "mana_producer", "produces": bounce[1], "amount": 1},
            {"kind": "mana_producer", "produces": bounce[2], "amount": 1},
        ]
    return None


def deterministic_abilities(card_json: dict[str, Any]) -> tuple[list[dict[str, Any]], bool]:
    """Return (abilities, needs_llm). Handles simple lands & keywords with 0 LLM tokens."""
    type_line = card_json.get("type_line", "")
    oracle = card_json.get("oracle_text", "") or ""
    keywords = [k.lower() for k in card_json.get("keywords", [])]
    supertypes, card_types, _ = parse_type_line(type_line)
    abilities: list[dict[str, Any]] = []

    if "haste" in keywords:
        abilities.append({"kind": "haste"})

    # Fast-path: pure basic land
    if "Basic" in supertypes and "Land" in card_types:
        produced = card_json.get("produced_mana", [])
        if produced:
            abilities.append({"kind": "mana_producer", "produces": "/".join(produced), "amount": 1})
        return abilities, False

    # Fast-path: pure fetchlands (sacrifice to search library for a land)
    if "Land" in card_types:
        low = oracle.lower()
        if (
            "sacrifice" in low
            and "search your library" in low
            and "onto the battlefield" in low
            and "{t}: add" not in low
        ):
            abilities.append({"kind": "mana_producer", "produces": "Any", "amount": 1})
            if "onto the battlefield tapped" in low and "unless" not in low:
                abilities.append({"kind": "enters_tapped"})
            return abilities, False

    if "Land" in card_types:
        dual = dual_land_abilities(card_json.get("name", ""), oracle)
        if dual:
            return abilities + dual, False

    # Fast-path: simple tap-for-mana land with no complex triggers
    if "Land" in card_types and len(oracle) < 120:
        low = oracle.lower()
        if "enters tapped" in low or "enters the battlefield tapped" in low:
            if "unless" not in low and "pay 2 life" not in low and "two or more opponents" not in low:
                abilities.append({"kind": "enters_tapped"})
        produced = card_json.get("produced_mana", [])
        if "add one mana of any color" in low:
            abilities.append({"kind": "mana_producer", "produces": "Any", "amount": 1})
            return abilities, False
        if produced and "search your library" not in low and "draw" not in low:
            # Scryfall lists the possible symbols, not their multiplicity.
            # Count a fixed, repeated output (Ancient Tomb), never an
            # activation cost, a conditional bonus or a choice of colors.
            amount = 1
            if len(produced) == 1:
                symbol = "{" + produced[0] + "}"
                direct = re.search(r"^\{T\}: Add ((?:\{[WUBRGC]\})+)\.", oracle, re.MULTILINE)
                if direct and direct[1] == symbol * direct[1].count(symbol):
                    amount = direct[1].count(symbol)
            abilities.append({"kind": "mana_producer", "produces": "/".join(produced), "amount": amount})
            return abilities, False

    # Fast-path: vanilla creature with empty oracle text
    if not oracle.strip():
        return abilities, False

    return abilities, True


def card_to_sexp(card_json: dict[str, Any], abilities: list[dict[str, Any]]) -> str:
    name = card_json["name"].split("//")[0].strip()
    mana_cost = parse_mana_cost(card_json.get("mana_cost", ""))
    cmc = sum(mana_cost.values())
    supertypes, card_types, subtypes = parse_type_line(card_json.get("type_line", ""))
    power = parse_pt(card_json.get("power"))
    toughness = parse_pt(card_json.get("toughness"))

    seen: set[str] = set()
    ab_sexps: list[str] = []
    for ab in abilities:
        s = ability_to_sexp(ab)
        if s and s not in seen:
            seen.add(s)
            ab_sexps.append(s)

    p_sexp = "()" if power is None else f"({power})"
    t_sexp = "()" if toughness is None else f"({toughness})"
    return (
        f"((name {sexp_atom(name)}) "
        f"(mana_cost ((generic {mana_cost['generic']}) (white {mana_cost['white']}) "
        f"(blue {mana_cost['blue']}) (black {mana_cost['black']}) "
        f"(red {mana_cost['red']}) (green {mana_cost['green']}) "
        f"(colorless {mana_cost['colorless']}))) "
        f"(cmc {cmc}) "
        f"(supertypes ({' '.join(supertypes)})) "
        f"(card_types ({' '.join(card_types)})) "
        f"(subtypes ({' '.join(sexp_atom(s) for s in subtypes)})) "
        f"(abilities ({' '.join(ab_sexps)})) "
        f"(power {p_sexp}) "
        f"(toughness {t_sexp}))"
    )


# === OpenAI-compatible Local LLM client (vLLM / llama-server / Ollama) ===

def extract_json_object(text: str) -> dict[str, Any]:
    text = text.strip()
    # Strip thinking tags if reasoning model emitted <think>...</think>
    text = re.sub(r"<think>.*?</think>", "", text, flags=re.DOTALL).strip()
    text = re.sub(r"^```(?:json)?\s*", "", text)
    text = re.sub(r"\s*```$", "", text)
    start = text.find("{")
    end = text.rfind("}")
    if start == -1 or end == -1 or end < start:
        raise ValueError(f"No JSON object found in model response: {text[:200]!r}")
    return json.loads(text[start : end + 1])


def classify_with_llm(
    card_json: dict[str, Any],
    *,
    base_url: str,
    model: str,
    api_key: str | None,
    timeout: float,
    max_tokens: int,
    reasoning_effort: str | None,
) -> tuple[list[dict[str, Any]], int]:
    user_msg = (
        f"Name: {card_json.get('name')}\n"
        f"Mana Cost: {card_json.get('mana_cost', '')}\n"
        f"Type: {card_json.get('type_line', '')}\n"
        f"Oracle Text:\n{card_json.get('oracle_text', '')}"
    )
    payload: dict[str, Any] = {
        "model": model,
        "temperature": 0.0,
        "max_tokens": max_tokens,
        "response_format": {"type": "json_object"},
        "messages": [
            {"role": "system", "content": SYSTEM_PROMPT},
            {"role": "user", "content": user_msg},
        ],
    }
    if reasoning_effort and reasoning_effort.lower() != "none":
        payload["reasoning_effort"] = reasoning_effort

    url = base_url.rstrip("/") + "/chat/completions"
    headers = {"Content-Type": "application/json"}
    if api_key:
        headers["Authorization"] = f"Bearer {api_key}"
    req = urllib.request.Request(
        url,
        data=json.dumps(payload).encode("utf-8"),
        headers=headers,
        method="POST",
    )
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        data = json.loads(resp.read().decode("utf-8"))
    choice = data["choices"][0]
    msg = choice.get("message", {})
    content = msg.get("content")
    tokens = int(data.get("usage", {}).get("completion_tokens", 0))
    if not content:
        finish = choice.get("finish_reason")
        rc_len = len(msg.get("reasoning_content") or "")
        raise ValueError(
            f"Empty message.content (finish_reason={finish!r}, "
            f"reasoning_content_chars={rc_len}, max_tokens={max_tokens}); try raising --max-tokens"
        )
    parsed = extract_json_object(content)
    abilities = parsed.get("abilities", [])
    if not isinstance(abilities, list):
        raise ValueError(f"'abilities' is not a list: {parsed!r}")
    return abilities, tokens


# === Built-in 12-card Commander benchmark (no internet required) ===

BENCHMARK_CARDS: list[tuple[dict[str, Any], set[str]]] = [
    (
        {
            "name": "Arcane Signet",
            "mana_cost": "{2}",
            "type_line": "Artifact",
            "oracle_text": "{T}: Add one mana of any color in your commander's color identity.",
        },
        {"mana_producer"},
    ),
    (
        {
            "name": "Cultivate",
            "mana_cost": "{2}{G}",
            "type_line": "Sorcery",
            "oracle_text": "Search your library for up to two basic land cards, reveal those cards, put one onto the battlefield tapped and the other into your hand, then shuffle.",
        },
        {"ramp"},
    ),
    (
        {
            "name": "Three Visits",
            "mana_cost": "{1}{G}",
            "type_line": "Sorcery",
            "oracle_text": "Search your library for a Forest card, put that card onto the battlefield, then shuffle.",
        },
        {"ramp"},
    ),
    (
        {
            "name": "Rhystic Study",
            "mana_cost": "{2}{U}",
            "type_line": "Enchantment",
            "oracle_text": "Whenever an opponent casts a spell, you may draw a card unless that player pays {1}.",
        },
        {"card_draw"},
    ),
    (
        {
            "name": "Demonic Tutor",
            "mana_cost": "{1}{B}",
            "type_line": "Sorcery",
            "oracle_text": "Search your library for a card, put that card into your hand, then shuffle.",
        },
        {"tutor"},
    ),
    (
        {
            "name": "Counterspell",
            "mana_cost": "{U}{U}",
            "type_line": "Instant",
            "oracle_text": "Counter target spell.",
        },
        {"interaction"},
    ),
    (
        {
            "name": "Cyclonic Rift",
            "mana_cost": "{1}{U}",
            "type_line": "Instant",
            "oracle_text": "Return target nonland permanent you don't control to its owner's hand. Overload {6}{U}.",
        },
        {"interaction"},
    ),
    (
        {
            "name": "Aesi, Tyrant of Gyre Strait",
            "mana_cost": "{4}{G}{U}",
            "type_line": "Legendary Creature — Serpent",
            "power": "5",
            "toughness": "5",
            "oracle_text": "You may play an additional land on each of your turns. Whenever a land enters the battlefield under your control, you may draw a card.",
        },
        {"extra_land_drop", "landfall_draw"},
    ),
    (
        {
            "name": "Birds of Paradise",
            "mana_cost": "{G}",
            "type_line": "Creature — Bird",
            "power": "0",
            "toughness": "1",
            "oracle_text": "Flying. {T}: Add one mana of any color.",
        },
        {"mana_producer"},
    ),
    (
        {
            "name": "Growth Spiral",
            "mana_cost": "{G}{U}",
            "type_line": "Instant",
            "oracle_text": "Draw a card. You may put a land card from your hand onto the battlefield.",
        },
        {"card_draw"},
    ),
    (
        {
            "name": "Heroic Intervention",
            "mana_cost": "{1}{G}",
            "type_line": "Instant",
            "oracle_text": "Permanents you control gain hexproof and indestructible until end of turn.",
        },
        {"interaction"},
    ),
    (
        {
            "name": "Craterhoof Behemoth",
            "mana_cost": "{5}{G}{G}{G}",
            "type_line": "Creature — Beast",
            "power": "5",
            "toughness": "5",
            "keywords": ["Haste"],
            "oracle_text": "Haste. When Craterhoof Behemoth enters, creatures you control gain trample and get +X/+X until end of turn, where X is the number of creatures you control.",
        },
        {"haste"},
    ),
]


def load_scryfall_bulk(path: Path) -> list[dict[str, Any]]:
    """Load Scryfall bulk data in .json, .jsonl, or .jsonl.gz format."""
    if path.suffix == ".gz":
        with gzip.open(path, "rt", encoding="utf-8") as fh:
            first = fh.read(1)
            fh.seek(0)
            if first == "[":
                return json.load(fh)
            return [json.loads(line) for line in fh if line.strip()]
    with path.open("r", encoding="utf-8") as fh:
        first = fh.read(1)
        fh.seek(0)
        if first == "[":
            return json.load(fh)
        return [json.loads(line) for line in fh if line.strip()]
def fetch_scryfall_named(card_name: str) -> dict[str, Any]:
    q = urllib.parse.urlencode({"exact": card_name})
    url = f"https://api.scryfall.com/cards/named?{q}"
    req = urllib.request.Request(
        url,
        headers={"User-Agent": "edh-sim-compiler/0.1", "Accept": "application/json"},
    )
    with urllib.request.urlopen(req, timeout=15) as resp:
        return json.loads(resp.read().decode("utf-8"))


def parse_decklist_names(path: Path) -> list[str]:
    names: list[str] = []
    for raw in path.read_text(encoding="utf-8").splitlines():
        line = raw.strip()
        if not line or line.startswith("//") or line.startswith("#"):
            continue
        low = line.lower()
        if low in {"commander:", "[commander]", "commander", "deck:", "[deck]", "mainboard:", "[mainboard]"}:
            continue
        if low.startswith("commander:"):
            line = line[10:].strip()
        line = line.split("#", 1)[0].strip()
        line = re.sub(r"\*CMDR\*", "", line, flags=re.IGNORECASE).strip()
        line = re.sub(r"^\d+x?\s+", "", line, flags=re.IGNORECASE).strip()
        if line and line not in names:
            names.append(line)
    return names


def parse_pod_json_names(path: Path) -> list[str]:
    pod = json.loads(path.read_text(encoding="utf-8"))
    names: list[str] = []
    seen: set[str] = set()
    for _seat, deck in pod:
        for card in [deck["commander"]] + deck["mainboard"]:
            name = str(card["name"]).strip()
            key = name.split("//")[0].strip().lower()
            if name and key not in seen:
                seen.add(key)
                names.append(name)
    return names


def normalize_scryfall_card(card_json: dict[str, Any]) -> dict[str, Any]:
    """Normalize DFC / MDFC / Adventure Scryfall records so front-face fields are populated."""
    faces = card_json.get("card_faces")
    if isinstance(faces, list) and faces:
        front = faces[0]
        merged = dict(card_json)
        if not merged.get("mana_cost") and front.get("mana_cost"):
            merged["mana_cost"] = front["mana_cost"]
        if not merged.get("oracle_text"):
            face_texts = [f.get("oracle_text", "") for f in faces if f.get("oracle_text")]
            merged["oracle_text"] = "\n//\n".join(face_texts)
        if not merged.get("type_line") and front.get("type_line"):
            merged["type_line"] = front["type_line"]
        if merged.get("power") is None and front.get("power") is not None:
            merged["power"] = front["power"]
        if merged.get("toughness") is None and front.get("toughness") is not None:
            merged["toughness"] = front["toughness"]
        return merged
    return card_json


def existing_names_in_sexp(path: Path) -> set[str]:
    """Read card names already compiled in an existing .sexp file for --resume."""
    if not path.exists():
        return set()
    names: set[str] = set()
    for line in path.read_text(encoding="utf-8").splitlines():
        m = re.match(r'^\(\(name\s+(?:"((?:\\.|[^"])*)"|([^\s()]+))\)', line.strip())
        if m:
            raw = m.group(1) if m.group(1) is not None else m.group(2)
            name = raw.replace('\\"', '"').replace("\\\\", "\\")
            names.add(name.lower())
    return names


def sanitize_abilities(card_json: dict[str, Any], abilities: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Deterministic post-LLM semantic guardrails against common tagging mistakes."""
    oracle = (card_json.get("oracle_text") or "").lower()
    _, card_types, _ = parse_type_line(card_json.get("type_line", ""))
    is_land = "Land" in card_types
    cleaned: list[dict[str, Any]] = []
    for ab in abilities:
        if not isinstance(ab, dict):
            continue
        ab = dict(ab)
        kind = str(ab.get("kind", "")).strip().lower()
        # Non-basic land ramp (Three Visits, Farseek, Skyshroud Claim) never mentions "basic"
        if kind == "ramp":
            if is_land:
                # Lands don't resolve spell Ramp in edh-sim; convert pure fetchlands to mana_producer
                continue
            if ab.get("basic_only") is True and "basic" not in oracle:
                ab["basic_only"] = False
        # Conditional shocklands / bondlands enter untapped in Commander play
        if kind == "enters_tapped" and ("pay 2 life" in oracle or "two or more opponents" in oracle):
            continue
        cleaned.append(ab)
    # Ensure fetchlands that somehow slipped past fast-path still produce mana
    if is_land and "search your library" in oracle and not any(
        str(a.get("kind", "")).lower() == "mana_producer" for a in cleaned
    ):
        cleaned.append({"kind": "mana_producer", "produces": "Any", "amount": 1})
        if "onto the battlefield tapped" in oracle and "unless" not in oracle:
            cleaned.append({"kind": "enters_tapped"})
    return cleaned


def process_card(
    card_json: dict[str, Any],
    *,
    rules_only: bool,
    base_url: str,
    model: str,
    api_key: str | None,
    timeout: float,
    max_tokens: int,
    reasoning_effort: str | None,
) -> tuple[str, list[dict[str, Any]], int, str | None]:
    card_json = normalize_scryfall_card(card_json)
    base_abs, needs_llm = deterministic_abilities(card_json)
    if rules_only or not needs_llm:
        sanitized = sanitize_abilities(card_json, base_abs)
        return card_to_sexp(card_json, sanitized), sanitized, 0, None
    try:
        llm_abs, toks = classify_with_llm(
            card_json,
            base_url=base_url,
            model=model,
            api_key=api_key,
            timeout=timeout,
            max_tokens=max_tokens,
            reasoning_effort=reasoning_effort,
        )
        merged = sanitize_abilities(card_json, base_abs + llm_abs)
        return card_to_sexp(card_json, merged), merged, toks, None
    except Exception as exc:  # noqa: BLE001
        sanitized = sanitize_abilities(card_json, base_abs)
        return card_to_sexp(card_json, sanitized), sanitized, 0, str(exc)


def run_benchmark(args: argparse.Namespace) -> int:
    t0 = time.perf_counter()
    results = []
    with concurrent.futures.ThreadPoolExecutor(max_workers=args.concurrency) as ex:
        futs = [
            (
                card,
                expected_kinds,
                ex.submit(
                    process_card,
                    card,
                    rules_only=args.rules_only,
                    base_url=args.base_url,
                    model=args.model,
                    api_key=args.api_key,
                    timeout=args.timeout,
                    max_tokens=args.max_tokens,
                    reasoning_effort=args.reasoning_effort,
                ),
            )
            for card, expected_kinds in BENCHMARK_CARDS
        ]
        for card, expected_kinds, fut in futs:
            sexp, abilities, toks, err = fut.result()
            got_kinds = {str(a.get("kind", "")).lower() for a in abilities}
            hit = expected_kinds.issubset(got_kinds) and err is None
            results.append((card["name"], expected_kinds, got_kinds, toks, err, hit, sexp))

    elapsed = time.perf_counter() - t0
    total_toks = sum(r[3] for r in results)
    hits = sum(1 for r in results if r[5])
    errors = sum(1 for r in results if r[4] is not None)

    print(f"Benchmark complete ({args.model if not args.rules_only else 'rules-only'})")
    print(f"  Cards:      {len(results)} | Passed: {hits}/{len(results)} | Errors: {errors}")
    print(f"  Elapsed:    {elapsed:.2f}s ({len(results) / max(elapsed, 1e-6):.2f} cards/s)")
    if total_toks:
        print(f"  Completion: {total_toks} tokens ({total_toks / max(elapsed, 1e-6):.1f} tok/s)")
    print()
    for name, exp, got, _toks, err, hit, _sexp in results:
        status = "PASS" if hit else "MISS"
        detail = f"ERROR: {err}" if err else f"expected>={sorted(exp)} got={sorted(got)}"
        print(f"  [{status}] {name:30s} {detail}")

    if args.out:
        Path(args.out).write_text("\n".join(r[6] for r in results) + "\n", encoding="utf-8")
        print(f"\nWrote {len(results)} sexp cards to {args.out}")
    return 0 if errors == 0 else 1


def main() -> int:
    parser = argparse.ArgumentParser(description="Compile Scryfall cards into edh-sim Card.t sexps")
    parser.add_argument("--benchmark", action="store_true", help="Run built-in 12-card Commander benchmark")
    parser.add_argument("--deck", type=Path, action="append", help="Compile all cards from one or more plain-text decklists (uses --scryfall-bulk if provided, else Scryfall API)")
    parser.add_argument("--pod", type=Path, action="append", help="Compile all cards from one or more Quadrille pod JSON files (e.g. data/playgroup_pod.json)")
    parser.add_argument("--scryfall-bulk", type=Path, help="Compile cards from a Scryfall oracle-cards.json bulk file")
    parser.add_argument("--limit", type=int, default=500, help="Max cards to compile from bulk file (default: 500; 0 = all)")
    parser.add_argument("--resume", action="store_true", help="Resume into an existing --out .sexp file, skipping already compiled cards")
    parser.add_argument("--no-sort-edhrec", action="store_true", help="Do not sort bulk cards by edhrec_rank ascending")
    parser.add_argument("--out", type=Path, help="Output .sexp catalog path")
    parser.add_argument("--rules-only", action="store_true", help="Skip LLM; run deterministic fast-path only")
    parser.add_argument(
        "--base-url",
        default="http://192.168.1.179:8000/v1",
        help="OpenAI-compatible base URL (default: sparky Flare http://192.168.1.179:8000/v1)",
    )
    parser.add_argument(
        "--model",
        default="inkling-2-mini",
        help="Model ID served by Flare / OpenAI-compatible server (default: inkling-2-mini)",
    )
    parser.add_argument("--api-key", default=None, help="Optional API key (not needed for Flare)")
    parser.add_argument(
        "--concurrency",
        type=int,
        default=12,
        help="Concurrent LLM requests (default: 12; keep <= 16 for sparky Flare max_concurrency)",
    )
    parser.add_argument(
        "--max-tokens",
        type=int,
        default=2048,
        help="Max completion tokens including reasoning_content (default: 2048)",
    )
    parser.add_argument("--timeout", type=float, default=120.0, help="Per-request HTTP timeout seconds (default: 120)")
    parser.add_argument(
        "--reasoning-effort",
        default="low",
        help="Reasoning effort sent to server (default: low; pass 'none' to omit)",
    )
    args = parser.parse_args()

    if args.concurrency < 1:
        parser.error("--concurrency must be >= 1")
    if args.max_tokens < 256:
        print(
            f"Warning: --max-tokens {args.max_tokens} may truncate reasoning_content + JSON; Flare recommends >= 1024",
            file=sys.stderr,
        )

    if args.benchmark:
        return run_benchmark(args)

    cards_json: list[dict[str, Any]] = []
    if args.deck or args.pod:
        names: list[str] = []
        seen_deck_names: set[str] = set()
        for deck_path in args.deck or []:
            for n in parse_decklist_names(deck_path):
                key = n.split("//")[0].strip().lower()
                if key not in seen_deck_names:
                    seen_deck_names.add(key)
                    names.append(n)
        for pod_path in args.pod or []:
            for n in parse_pod_json_names(pod_path):
                key = n.split("//")[0].strip().lower()
                if key not in seen_deck_names:
                    seen_deck_names.add(key)
                    names.append(n)
        source_count = len(args.deck or []) + len(args.pod or [])
        if args.resume and args.out:
            existing = existing_names_in_sexp(args.out)
            before = len(names)
            names = [n for n in names if n.split("//")[0].strip().lower() not in existing]
            print(
                f"Deck/Pod mode: {before} unique cards across {source_count} source(s), "
                f"{before - len(names)} already in {args.out}, {len(names)} missing.",
                file=sys.stderr,
                flush=True,
            )
        if args.scryfall_bulk and names:
            raw = load_scryfall_bulk(args.scryfall_bulk)
            by_name: dict[str, dict[str, Any]] = {}
            for c in raw:
                if c.get("layout") in {"token", "emblem", "art_series", "double_faced_token"}:
                    continue
                full_key = c["name"].strip().lower()
                front_key = c["name"].split("//")[0].strip().lower()
                if full_key not in by_name:
                    by_name[full_key] = c
                if front_key not in by_name:
                    by_name[front_key] = c
            for name in names:
                hit = by_name.get(name.strip().lower()) or by_name.get(name.split("//")[0].strip().lower())
                if hit:
                    cards_json.append(hit)
                else:
                    try:
                        cards_json.append(fetch_scryfall_named(name))
                        time.sleep(0.08)
                    except urllib.error.URLError as exc:
                        print(f"Warning: failed to fetch {name!r}: {exc}", file=sys.stderr)
        elif names:
            print(f"Fetching {len(names)} cards from Scryfall API...", file=sys.stderr)
            for name in names:
                try:
                    cards_json.append(fetch_scryfall_named(name))
                    time.sleep(0.08)  # Respect Scryfall's 10 req/sec guideline
                except urllib.error.URLError as exc:
                    print(f"Warning: failed to fetch {name!r}: {exc}", file=sys.stderr)
    elif args.scryfall_bulk:
        raw = load_scryfall_bulk(args.scryfall_bulk)
        eligible = [
            c
            for c in raw
            if c.get("legalities", {}).get("commander") == "legal"
            and c.get("layout") not in {"token", "emblem", "art_series", "double_faced_token"}
        ]
        if not args.no_sort_edhrec:
            eligible.sort(key=lambda c: c.get("edhrec_rank") if isinstance(c.get("edhrec_rank"), int) else 10**9)
        seen_names: set[str] = set()
        deduped: list[dict[str, Any]] = []
        for c in eligible:
            front_name = c["name"].split("//")[0].strip().lower()
            if front_name not in seen_names:
                seen_names.add(front_name)
                deduped.append(c)
        if args.limit > 0:
            deduped = deduped[: args.limit]
        cards_json = deduped
    else:
        parser.error("Specify one of --benchmark, --deck, --pod, or --scryfall-bulk")

    already_done: set[str] = set()
    if args.resume and args.out:
        already_done = existing_names_in_sexp(args.out)
        if already_done:
            before = len(cards_json)
            cards_json = [
                c
                for c in cards_json
                if c["name"].split("//")[0].strip().lower() not in already_done
            ]
            print(
                f"Resuming {args.out}: skipping {before - len(cards_json)} already compiled cards, "
                f"{len(cards_json)} remaining.",
                file=sys.stderr,
                flush=True,
            )

    if not cards_json:
        print("Nothing left to compile.", file=sys.stderr)
        return 0

    t0 = time.perf_counter()
    errors = 0
    total_toks = 0
    done_count = 0
    total = len(cards_json)

    out_fh = None
    if args.out:
        args.out.parent.mkdir(parents=True, exist_ok=True)
        mode = "a" if args.resume and args.out.exists() else "w"
        out_fh = args.out.open(mode, encoding="utf-8")

    try:
        with concurrent.futures.ThreadPoolExecutor(max_workers=args.concurrency) as ex:
            future_to_name = {
                ex.submit(
                    process_card,
                    c,
                    rules_only=args.rules_only,
                    base_url=args.base_url,
                    model=args.model,
                    api_key=args.api_key,
                    timeout=args.timeout,
                    max_tokens=args.max_tokens,
                    reasoning_effort=args.reasoning_effort,
                ): c["name"]
                for c in cards_json
            }
            for fut in concurrent.futures.as_completed(future_to_name):
                name = future_to_name[fut]
                sexp, _abs, toks, err = fut.result()
                done_count += 1
                total_toks += toks
                if err:
                    errors += 1
                    print(
                        f"Warning ({name}): LLM error ({err}); fell back to deterministic tags",
                        file=sys.stderr,
                        flush=True,
                    )
                if out_fh is not None:
                    out_fh.write(sexp + "\n")
                    out_fh.flush()
                else:
                    sys.stdout.write(sexp + "\n")
                if done_count % 50 == 0 or done_count == total:
                    elapsed = time.perf_counter() - t0
                    rate = done_count / max(elapsed, 1e-6)
                    tok_rate = total_toks / max(elapsed, 1e-6)
                    print(
                        f"Progress: {done_count}/{total} cards ({rate:.2f} cards/s, "
                        f"{tok_rate:.1f} tok/s, {errors} fallbacks, {elapsed:.1f}s elapsed)",
                        file=sys.stderr,
                        flush=True,
                    )
    finally:
        if out_fh is not None:
            out_fh.close()

    elapsed = time.perf_counter() - t0
    if args.out:
        print(
            f"Compiled {done_count} cards to {args.out} in {elapsed:.2f}s "
            f"({errors} fallbacks, {total_toks} completion tokens)",
            file=sys.stderr,
        )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

#!/usr/bin/env python3
"""Scryfall -> edh-sim Card.t S-expression compiler & TensorFold benchmark.

Zero external Python dependencies (stdlib only). Defaults to TensorFold on
http://127.0.0.1:18655/v1 serving NemoChonk-Nano-95B-A7B-Preview. Remote or
authenticated endpoints require HTTPS.

Key design:
  1. Deterministic extraction from Scryfall JSON handles mana_cost, cmc,
     supertypes, card_types, subtypes, power/toughness, and obvious land/haste
     keywords so the LLM never hallucinates card stats.
  2. Local TensorFold LLM only classifies oracle_text into edh-sim's tagged
     Ability DSL, returning strict JSON (`response_format: json_object`) with a
     constant system prompt to maximize built-in prefix caching.
  3. Emits canonical S-expressions parseable directly by OCaml's Card.t_of_sexp
     and verifiable with `dune exec quadrille -- goldfish validate-catalog <out.sexp>`.

Examples:
  # 1. Benchmark NemoChonk-Nano-95B-A7B-Preview across 12 Commander cards
  python3 tools/compile_catalog.py --benchmark --out /tmp/bench_tensorfold.sexp

  # 2. Compile unknown cards from a decklist via Scryfall API + TensorFold
  python3 tools/compile_catalog.py --deck decks/my_deck.txt --out custom_catalog.sexp

  # 3. Batch-compile a Scryfall oracle-cards.json bulk file (Commander-legal)
  python3 tools/compile_catalog.py --scryfall-bulk oracle-cards.json \
    --limit 500 --concurrency 12 --out scryfall_500.sexp
"""

from __future__ import annotations

import argparse
import concurrent.futures
import gzip
import http.client
import json
import os
import re
import select
import ssl
import sys
import threading
import time
import urllib.error
import urllib.parse
import urllib.request
from collections import Counter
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

VALID_SUPERTYPES = {"Basic", "Legendary", "Snow", "World", "Ongoing"}
VALID_CARD_TYPES = {
    "Land",
    "Creature",
    "Artifact",
    "Enchantment",
    "Instant",
    "Sorcery",
    "Planeswalker",
    "Battle",
    "Kindred",
}


# === S-expression formatting matching Core's Card.t_of_sexp ===

def sexp_atom(s: str) -> str:
    if not s or any(ch.isspace() or ch in '()"\\;' for ch in s):
        escaped = s.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n")
        return f'"{escaped}"'
    return s


def mana_cost_to_sexp(mana_cost_str: str) -> tuple[str, int]:
    """Match Card_metadata's first-face cost, including Mana.Cost's optional fields."""
    counts = dict.fromkeys(("generic", "white", "blue", "black", "red", "green", "colorless"), 0)
    special = []
    special_value = 0
    for sym in re.findall(r"\{([^}]+)\}", (mana_cost_str or "").split("//")[0].upper()):
        if sym.isdigit():
            counts["generic"] += int(sym)
        elif sym in COLOR_MAP:
            counts[COLOR_MAP[sym].lower()] += 1
        elif sym in {"C", "S", "X"}:
            field = {"C": "colorless", "S": "snow", "X": "x_count"}[sym]
            counts[field] = counts.get(field, 0) + 1
        elif "/" in sym:
            parts = sym.split("/")
            colors = [COLOR_MAP[x] for x in parts if x in COLOR_MAP]
            # Keep the accepted shapes in sync with Mana.Cost.parse_slash_symbol.
            single = {"P": "Phyrexian", "2": "Two_brid", "C": "Colorless_hybrid"}
            if len(parts) == 2 and len(set(colors)) == 2:
                kind = "Hybrid"
            elif len(parts) == 2 and len(colors) == 1 and set(parts).intersection(single):
                kind = single[next(p for p in parts if p in single)]
            elif len(parts) == 3 and len(set(colors)) == 2 and "P" in (parts[0], parts[-1]):
                kind = "Hybrid_phyrexian"
            else:
                raise ValueError(f"Invalid compound mana symbol: {{{sym}}}")
            special.append(f"({kind} {' '.join(colors)})")
            special_value += 2 if kind == "Two_brid" else 1

    fields = [f"({name} {n})" for name, n in counts.items()]
    if special:
        fields.append(f"(special_pips ({' '.join(special)}))")
    return "(" + " ".join(fields) + ")", sum(counts.values()) - counts.get("x_count", 0) + special_value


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


def fetches_land(oracle: str) -> bool:
    """Check that a library search puts a land onto the battlefield."""
    return bool(
        re.search(
            r"\bsearch your library for [^.\n]*\b(?:land|plains|island|swamp|mountain|forest|gate|desert)\b"
            r"[^.\n]*onto the battlefield",
            oracle,
            re.IGNORECASE,
        )
    )


def implicit_mana(card_json: dict[str, Any]) -> dict[str, Any] | None:
    """Estimate one use of an indirect mana source without an explicit 'Add' clause."""
    if card_json.get("type_line") == "Stickers":
        return None
    text = (card_json.get("oracle_text") or "").lower()
    if card_json.get("layout") == "modal_dfc":
        text = text.split("//")[0]
    # Model the extra mana from tapping one source for one mana. The simulator
    # already counts the original source and has no multiplier role.
    multiplier = re.search(
        r"\bif you tap a (?:permanent|basic land) for mana, it produces "
        r"(twice|three times) as much of that mana instead\.", text
    )
    if multiplier:
        extra = 1 if multiplier[1] == "twice" else 2
        return {"kind": "mana_producer", "produces": "Any", "amount": extra}
    # Only include explicit grants of land abilities that include mana abilities.
    if re.search(
        r"\b(?:has|have) all activated abilities of all "
        r"(?:lands on the battlefield|land cards in all graveyards|land cards exiled with [^.\n]+)\.",
        text,
    ):
        return {"kind": "mana_producer", "produces": "Any", "amount": 1}
    # Forest is a basic land type even on a creature token. Use one token as
    # the estimate when the number created depends on X or prior casts.
    if re.search(r"(?:^|, )create (?:a|x) 1/1 green forest dryad land creature tokens?\b", text, re.MULTILINE):
        return {"kind": "mana_producer", "produces": "G", "amount": 1}
    if "forest land" not in text or "Creature" not in parse_type_line(card_json.get("type_line", ""))[1]:
        return None
    # Ashaya includes herself. Yedora returns a dead creature as a new source.
    # Changing the type of an existing land does not create another source.
    if (
        "nontoken creatures you control are forest lands" in text
        or (
            "creature you control dies" in text
            and "face down under its owner's control. it's a forest land." in text
        )
    ):
        return {"kind": "mana_producer", "produces": "G", "amount": 1}
    return None


def has_mana_evidence(card_json: dict[str, Any]) -> bool:
    """Check for mana in Scryfall, including indirect sources missing produced_mana."""
    oracle = (card_json.get("oracle_text") or "").lower()
    produced = card_json.get("produced_mana")
    if card_json.get("layout") == "modal_dfc":
        # Top-level produced_mana is the union of separately playable faces.
        front = (card_json.get("card_faces") or [{}])[0]
        oracle = (front.get("oracle_text") or oracle.split("//")[0]).lower()
        produced = front.get("produced_mana")
    # The controller of the disabled permanent gets its new ability.
    if re.search(r'\benchanted permanent is a (?:colorless land|treasure artifact) with "\{t\}', oracle):
        return False
    if produced or implicit_mana(card_json):
        return True
    if re.search(r"\badds? (?:\{[wubrgc]\}|[^.\n]{0,60}\bmana\b)", oracle):
        return True
    if re.search(r"\b(?:treasure|gold|powerstone|heartwood|vibranium|land|spawn|scion) tokens?\b", oracle):
        return True
    if re.search(r"\bfirebending (?:\d+|x)\b", oracle):
        return True
    if "double the amount of each type of unspent mana" in oracle:
        return True
    if "enter as a copy of any land on the battlefield" in oracle:
        return True
    _, types, subtypes = parse_type_line(card_json.get("type_line", ""))
    return "Land" in types and (
        bool({"Plains", "Island", "Swamp", "Mountain", "Forest"}.intersection(subtypes))
        or "choose a basic land type" in oracle
        or "copy of any land" in oracle
        or fetches_land(oracle)
    )


def fixed_tap_mana(card_json: dict[str, Any]) -> list[dict[str, Any]] | None:
    """Net simultaneous output. An empty list means zero gain, None means unknown."""
    text = card_json.get("oracle_text") or ""
    if card_json.get("type_line") == "Stickers":
        return None
    # The simulator already counts the enchanted or affected land. Replacing
    # its tap with a choice of colors gives no extra mana. Count only the
    # increase over a one-mana land, once per representative tap.
    if (
        text.lower().count("add ") == 1
        and "Land" not in parse_type_line(card_json.get("type_line", ""))[1]
        and not re.search(r"\b(?:treasure|powerstone|gold) tokens?\b", text, re.IGNORECASE)
    ):
        grant = re.search(
            r'^(?:Enchanted land has|(?:Basic lands|Lands) you control have|All lands have|'
            r'as long as enchanted permanent is a land, it has) '
            r'"\{T\}: Add (one mana of any color|(?:two|three) mana of any one color|\{([WUBRGC])\}\{\2\})[."]',
            text,
            re.IGNORECASE | re.MULTILINE,
        )
        if grant:
            output = grant[1].lower()
            if output == "one mana of any color":
                return []
            color = grant[2].upper() if grant[2] else "Any"
            amount = 2 if output.startswith("three ") else 1
            return [{"kind": "mana_producer", "produces": color, "amount": amount}]
    if "//" in text:
        return None
    # Shimmering Grotto and similar sources only gain mana from their colorless
    # ability. Changing the color of existing mana gives no additional mana.
    count = text.lower().count("add ")
    if not count:
        return None
    if count > 1:
        outputs = [line for line in text.splitlines() if "add " in line.lower()]
        if "{T}: Add {C}." not in outputs:
            return None
        outputs.remove("{T}: Add {C}.")
        for line in outputs:
            mode = re.fullmatch(r"\{([1-9]\d*)\}, \{T\}: Add ([^.]+)\.", line)
            if not mode:
                return None
            output = mode[2]
            if output == "one mana of any color" or re.fullmatch(
                r"\{[WUBRG]\}(?:, \{[WUBRG]\})*,? or \{[WUBRG]\}", output
            ):
                amount = 1
            elif re.fullmatch(r"(?:\{[WUBRGC]\})+", output):
                amount = output.count("{")
            elif output == "five mana in any combination of colors":
                amount = 5
            else:
                return None
            if int(mode[1]) < amount:
                return None
        return [{"kind": "mana_producer", "produces": "C", "amount": 1}]
    # Multiple Mana_producer tags add together in game.
    match = re.search(
        r"^\{T\}(?:, Pay \d+ life)?: Add ((?:\{[WUBRGC]\})+)\.(?! Activate only\b)", text, re.MULTILINE
    )
    if not match:
        return None
    symbols = Counter(re.findall(r"\{([WUBRGC])\}", match[1]))
    return [
        {"kind": "mana_producer", "produces": symbol, "amount": amount}
        for symbol, amount in symbols.items()
    ]


def net_tap_choice(card_json: dict[str, Any]) -> dict[str, Any] | None:
    """Recognize two common single-mana sources in the goldfish abstraction."""
    text = card_json.get("oracle_text") or ""
    # A Signet spends one mana to produce two. Talismans and painlands can
    # tap for colorless OR one of two colors. Follow Card_db's one-mana choice.
    match = re.fullmatch(r"\{1\}, \{T\}: Add \{([WUBRG])\}\{([WUBRG])\}\.", text)
    if not match:
        match = re.fullmatch(
            r"\{T\}: Add \{C\}\.\n\{T\}: Add \{([WUBRG])\} or \{([WUBRG])\}\. "
            r"This (?:artifact|land) deals 1 damage to you\.", text
        )
    if not match or match[1] == match[2]:
        return None
    return {"kind": "mana_producer", "produces": f"{match[1]}/{match[2]}", "amount": 1}


def contradicted_roles(card_json: dict[str, Any]) -> dict[str, str]:
    """Narrow exclusions for misread clauses. Leave additional effects for review."""
    text = re.sub(r"\([^()]*\)", "", card_json.get("oracle_text") or "").lower()
    conflicts = {}
    if faces := card_json.get("card_faces"):
        front = (faces[0].get("oracle_text") or "").lower()
        other = " ".join(face.get("oracle_text") or "" for face in faces[1:]).lower()
        if re.search(r"\bhaste\b", other) and not re.search(r"\b(?:haste|riot)\b", front):
            conflicts["Haste"] = "Only another face has haste"
    # Counting keywords on other creatures doesn't confer them on the source.
    remainder = re.sub(r"\bnumber of abilities from among [^.]+ found among\b", "", text)
    if remainder != text:
        if not re.search(r"\b(?:haste|riot)\b", remainder):
            conflicts["Haste"] = "Haste occurs only in a list of abilities being counted"
        if not re.search(
            r"\b(?:ward|hexproof|shroud|indestructible|protection|prevent|regenerate|shield)\b", remainder
        ):
            conflicts["Protection"] = "Counting defensive abilities does not grant them"
    if (
        "you would draw a card" in text
        and "instead" in text
        and "into" in text
        and "hand" in text
        and len(re.findall(r"\bdraw\b", text)) == 1
        and not re.search(r"\b(?:investigate|discover|connive|learn|clue)\b", text)
    ):
        conflicts["Card_draw"] = "Replaces a draw without granting an additional draw"
    if "collect evidence" in text and not re.search(
        r"\b(?:draw|draws|library|investigate|clue|discover|connive|learn)\b", text
    ):
        conflicts["Card_draw"] = "Collect evidence measures mana value in the graveyard"
    if "exile them in a face-down pile" in text and "shuffle that pile" in text:
        conflicts["Tutor"] = "The shuffled, exiled pile gives no immediate access to a selected card"

    # Look for a second effect before discarding either interaction role.
    rest = re.sub(r"\bgets? -[\dx]+/-0\b", "", text)
    # Exiling the source before the colon pays for an ability, as on Plaza of Heroes.
    # Legendary permanents can refer to themselves by their name or short name.
    name = (card_json.get("name") or "").lower().split("//")[0].strip()
    sources = [r"this (?:land|artifact|creature|enchantment)"]
    if name:
        sources.extend([re.escape(name), re.escape(name.split(",")[0])])
    rest = re.sub(r"\bexile (?:" + "|".join(sources) + r"):", "", rest)
    if rest != text:
        rest = re.sub(r"\bput an enlightened counter on target angel\.", "", rest)
        rest = re.sub(
            r"\bwhen it's put into a graveyard this turn, return that card to the battlefield "
            r"under its owner's control\.", "", rest,
        )
    # Watching another player's sacrifice is different from causing it.
    rest = re.sub(
        r"\bwhenever an opponent sacrifices [^,.\n]+, "
        r"(?:this creature deals \d+ damage to them|that player gets [\w-]+ poison counters?)\.",
        "", rest,
    )
    rest = re.sub(
        r"\bexile (?:up to \w+ )?target (?:player's |opponent's |(?:\w+ ){0,2}cards? from [^.\n]{0,24})"
        r"graveyards?\b", "", rest
    )
    if rest != text:
        rest = re.sub(r"\bcards? put into their graveyard\b", "", rest)
    rest = re.sub(
        r"\breturn (?:another )?target [^.\n]{0,55}you (?:both own and )?control "
        r"to (?:its owner's|your) hand\b", "", rest
    )
    rest = re.sub(
        r"\bdestroy target (?:artifact, creature, or land|artifact|creature|land|permanent) you control\b",
        "", rest,
    )
    rest = re.sub(
        r"\bthis creature fights another target creature you control\."
        r"(?: when this creature dies this turn, return it to the battlefield transformed under your control\.)?",
        "", rest,
    )
    # Twisted Reflection can apply its power penalty before switching power and toughness.
    if rest != text and not re.search(
        r"\b(?:destroy|exile|return|put|shuffle|sacrifice|fight|damage|airbend|remove|annihilator|flanking)\w*\b"
        r"|/-[1-9x]|toughness 0/0|(?:and|or) (?:another )?target"
        r"|\bswitch [^.\n]*power and toughness\b", rest
    ):
        for role in ("Removal", "Board_wipe"):
            conflicts[role] = "No opposing permanent is removed, damaged or reduced in toughness"
    return conflicts


def required_interactions(card_json: dict[str, Any]) -> dict[str, str]:
    """Recognize effects easily missed by literal searches for destruction or exile."""
    if card_json.get("type_line") == "Stickers":
        return {}
    text = (card_json.get("oracle_text") or "").lower()
    if card_json.get("layout") == "modal_dfc":
        text = text.split("//")[0]
    roles = {}
    # Unbounded groups include older wording without "all" or "each".
    if re.search(
        r'(?:^|[.,:•—"\n]|\band\b)\s*'
        r"(?:(?:all |other )?(?:non[\w-]+ |white |blue |black |red |green )?creatures"
        r"(?: with flying)?(?: your opponents control| you don't control"
        r"| (?:target opponent|target player|defending player|enchanted player) controls)?"
        r"|creature tokens) get [+\-−]?(?:\d+|x)/[\-−](?:[1-9]\d*|x)\b",
        text,
    ):
        roles["Board_wipe"] = "Toughness loss for an entire creature class"
    # A clause starting with "this creature" would only damage the source.
    for subject in re.findall(
        r"(?:^|[.:•—\n])\s*(target|each)(?: tapped)? creature deals "
        r"(?:(?:\d+|x) )?damage(?: equal to its power)? to itself\b",
        text,
    ):
        roles["Removal" if subject == "target" else "Board_wipe"] = "Creature damages itself"
    # Require a printed ability or an explicit grant. A card can also mention a
    # keyword when counting abilities or causing another card to lose it.
    if re.search(
        r"(?:^|; |^(?:flying|haste|shroud), |\b(?:has|have|gains?) (?:trample and )?)"
        r"(?:annihilator (?:[1-9]\d*|x)|flanking)\b",
        text, re.MULTILINE,
    ):
        roles["Removal"] = "Attack forces sacrifice or a blocker loses toughness"
    # Removing a planeswalker's last loyalty counter puts it into the graveyard.
    if re.search(
        r"\bremove all counters from (?:up to one )?target (?:nonland )?permanent(?: or opponent)?\.",
        text,
    ):
        roles["Removal"] = "Can remove all loyalty from an opposing planeswalker"
    if "remove all counters from all permanents" in text:
        roles["Board_wipe"] = "Removes all loyalty from every planeswalker"
    if "the owner of target nonland permanent puts it on their choice of the top or bottom of their library" in text:
        roles["Removal"] = "The owner chooses where in the library the permanent goes"
    if 'enchanted permanent has "at the beginning of your end step, sacrifice this permanent' in text:
        roles["Removal"] = "The enchanted permanent's controller must sacrifice it"
    if re.search(r"\b(?:target|each) opponent blights (?:[1-9]\d*|x)\b", text):
        roles["Removal"] = "An opponent must put negative counters on a creature they control"
    if re.search(
        r"\b(?:that source's controller sacrifices that many permanents|"
        r"target players each lose \d+ life and sacrifice a creature|"
        r"each player whose coin comes up tails sacrifices a creature) of their choice\b",
        text,
    ):
        roles["Removal"] = "An opposing player can be forced to sacrifice a permanent"
    if re.search(
        r"\beach (?:blocking|blocked) creature is sacrificed by its controller\b|"
        r"\beach player [^.\n]+, then sacrifices all artifacts they control\b",
        text,
    ):
        roles["Board_wipe"] = "A whole class of permanents is sacrificed"
    return roles


def shock_or_bond_land(oracle: str) -> bool:
    """Only the entry condition matters. Paying life to activate a land is unrelated."""
    oracle = oracle.lower().replace("enters the battlefield", "enters")
    return (
        "enters tapped unless you have two or more opponents" in oracle
        or ("you may pay 2 life. if you don't," in oracle and "enters tapped" in oracle)
    )


def conditional_land_tapped(oracle: str) -> bool | None:
    """Goldfish estimates the opening turns of a multiplayer game."""
    text = oracle.split("//")[0].lower().replace("enters the battlefield", "enters")
    if shock_or_bond_land(text):
        return False
    if "enters tapped unless " in text:
        return not (
            "unless you control two or fewer other lands" in text
            or "unless it's your first, second, or third turn" in text
        )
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

    # Sticker sheets are legal auxiliary objects, not spells or permanents.
    if type_line == "Stickers":
        return [], False

    if "haste" in keywords:
        # A front face can grant haste to someone else while the back has it.
        faces = card_json.get("card_faces")
        if not faces or re.search(r"(?:^|, )haste\b", faces[0].get("oracle_text") or "", re.I | re.M):
            abilities.append({"kind": "haste"})

    if choice := net_tap_choice(card_json):
        return abilities + [choice], False

    # Fast-path: pure basic land
    if "Basic" in supertypes and "Land" in card_types:
        produced = card_json.get("produced_mana", [])
        if produced:
            abilities.append({"kind": "mana_producer", "produces": "/".join(produced), "amount": 1})
        return abilities, False

    # Only skip classification when every line is accounted for. Short lands
    # can still have protection, removal or a second activated ability.
    if "Land" in card_types:
        low = oracle.lower()
        if "sacrifice" in low and fetches_land(low) and "{t}: add" not in low:
            abilities.append({"kind": "mana_producer", "produces": "Any", "amount": 1})
            if "onto the battlefield tapped" in low and "unless" not in low:
                abilities.append({"kind": "enters_tapped"})
            return abilities, len(oracle.splitlines()) != 1

        dual = dual_land_abilities(card_json.get("name", ""), oracle)
        if dual:
            return abilities + dual, False

        # A tap that spends at least as many colored/colorless pips as it
        # produces cannot increase the pool. Ignore a conditional bonus when
        # estimating a sole tap ability on an empty board.
        paid = re.fullmatch(r"((?:\{[WUBRGC]\})+), \{T\}: Add ((?:\{[WUBRGC]\})+)\.", oracle)
        if paid and paid[1].count("{") >= paid[2].count("{"):
            return abilities, False
        base = re.fullmatch(
            r"(\{T\}: Add (?:\{[WUBRGC]\})+\.) "
            r"(?:This land deals \d+ damage to you|If you control an? \w+, add (?:\{[WUBRGC]\})+ instead)\.",
            oracle,
        )
        if base:
            return abilities + fixed_tap_mana({"oracle_text": base[1]}), False

        lines = []
        name = re.escape(card_json.get("name", "").split(",")[0])
        for line in oracle.splitlines():
            if re.fullmatch(rf"(?:This land|{name}) enters (?:the battlefield )?tapped(?: unless [^.]+)?\.", line):
                if conditional_land_tapped(line) is not False:
                    abilities.append({"kind": "enters_tapped"})
            elif not shock_or_bond_land(line):
                lines.append(line.removeprefix("(").removesuffix(")"))
        if lines and all(re.fullmatch(
            r"(?:\{\d+\}, )?\{T\}(?:, Pay \d+ life)?: Add [^.]+\.(?: Spend this mana [^.]+\.)?", line
        ) for line in lines):
            if fixed := fixed_tap_mana({"oracle_text": "\n".join(lines)}):
                return abilities + fixed, False
        if len(lines) == 1:
            tap = lines[0]
            if tap == "{T}: Add one mana of any color.":
                return abilities + [{"kind": "mana_producer", "produces": "Any", "amount": 1}], False
            if re.fullmatch(r"\{T\}: Add \{[WUBRG]\}(?:, \{[WUBRG]\})*,? or \{[WUBRG]\}\.", tap):
                colors = re.findall(r"\{([WUBRG])\}", tap)
                return abilities + [{"kind": "mana_producer", "produces": "/".join(colors), "amount": 1}], False

    # Fast-path: vanilla or pure French-vanilla combat-keyword creature
    if not oracle.strip():
        return abilities, False

    if (
        "Creature" in card_types
        and "Land" not in card_types
        and "//" not in type_line
        and "//" not in oracle
        and not card_json.get("card_faces")
    ):
        stripped = re.sub(r"\([^()]*\)", "", oracle)
        tokens = [
            tok.strip().rstrip(".;").lower()
            for tok in re.split(r"[\n,]+", stripped)
            if tok.strip().rstrip(".;")
        ]
        if tokens and all(tok in FRENCH_VANILLA_KEYWORDS for tok in tokens):
            if "haste" in tokens and not any(ab.get("kind") == "haste" for ab in abilities):
                abilities.append({"kind": "haste"})
            return abilities, False

    return abilities, True


def card_to_sexp(card_json: dict[str, Any], abilities: list[dict[str, Any]]) -> str:
    name = card_json["name"].split("//")[0].strip()
    mana_cost, front_value = mana_cost_to_sexp(card_json.get("mana_cost", ""))
    # Scryfall supplies the combined mana value for split cards and meld results.
    cmc = safe_int(card_json.get("cmc"), front_value)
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
        f"(mana_cost {mana_cost}) "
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
        raise ValueError("No JSON object found in model response")
    return json.loads(text[start : end + 1])


def model_endpoint(base_url: str, api_key: str | None) -> tuple[str, str, int | None, str]:
    """Validate before any I/O. Return the only destination allowed to receive the request."""
    invalid = "Expected a model base URL with a host, optional port and path only"
    if not re.fullmatch(r"[!-~]+", base_url):
        raise ValueError(invalid)
    try:
        url = urllib.parse.urlsplit(base_url)
        host, port = url.hostname, url.port
    except ValueError:
        raise ValueError(invalid) from None
    if (url.scheme not in {"http", "https"} or not host or port == 0
            or not re.fullmatch(r"(?:[a-zA-Z0-9.-]+|\[[a-fA-F0-9:.]+\])(?::[0-9]+)?", url.netloc)
            or "?" in base_url or "#" in base_url or "\\" in base_url
            or url.path.startswith("//")):
        raise ValueError(invalid)
    if api_key is not None and not re.fullmatch(r"[a-zA-Z0-9._~+/=-]+", api_key):
        raise ValueError("Invalid model bearer token")
    if url.scheme == "http":
        if api_key is not None or host not in {"127.0.0.1", "localhost", "::1"}:
            raise ValueError("HTTPS is required except for keyless loopback models")
        if host == "localhost":
            host = "127.0.0.1"
    return url.scheme, host, port, url.path.rstrip("/") + "/chat/completions"


FRENCH_VANILLA_KEYWORDS = frozenset({
    "changeling",
    "deathtouch",
    "decayed",
    "defender",
    "double strike",
    "fear",
    "first strike",
    "flash",
    "flying",
    "haste",
    "horsemanship",
    "infect",
    "intimidate",
    "lifelink",
    "menace",
    "prowess",
    "reach",
    "shadow",
    "skulk",
    "trample",
    "vigilance",
    "wither",
})

_THREAD_LOCAL_HTTP = threading.local()
_OPEN_CONNECTIONS_LOCK = threading.Lock()
_OPEN_CONNECTIONS: set[http.client.HTTPConnection] = set()


def _discard_connection(conn: http.client.HTTPConnection | None) -> None:
    if conn is None:
        return
    with _OPEN_CONNECTIONS_LOCK:
        _OPEN_CONNECTIONS.discard(conn)
    try:
        conn.close()
    except OSError:
        pass


def close_thread_connection() -> None:
    """Close and discard any cached keep-alive HTTP(S) connection for this thread."""
    conn = getattr(_THREAD_LOCAL_HTTP, "conn", None)
    _THREAD_LOCAL_HTTP.conn = None
    _THREAD_LOCAL_HTTP.key = None
    _discard_connection(conn)


def close_all_connections() -> None:
    """Close all pooled HTTP(S) connections across worker threads."""
    close_thread_connection()
    with _OPEN_CONNECTIONS_LOCK:
        conns = list(_OPEN_CONNECTIONS)
        _OPEN_CONNECTIONS.clear()
    for conn in conns:
        try:
            conn.close()
        except OSError:
            pass


def _path_fingerprint(path_str: str | None) -> tuple[str | None, int | None, int | None]:
    if not path_str:
        return None, None, None
    try:
        st = os.stat(path_str)
        return path_str, st.st_mtime_ns, st.st_size
    except OSError:
        return path_str, None, None


def _is_connection_idle_healthy(conn: http.client.HTTPConnection) -> bool:
    """Return True only if an idle keep-alive socket has no pending EOF/close/error."""
    sock = conn.sock
    if sock is None:
        return False
    try:
        if isinstance(sock, ssl.SSLSocket) and sock.pending() > 0:
            return False
        readable, _, errored = select.select([sock], [], [sock], 0.0)
        return not readable and not errored
    except (OSError, ValueError):
        return False


def _contains_secret(obj: Any, secret: str) -> bool:
    if isinstance(obj, str):
        return secret in obj
    if isinstance(obj, dict):
        return any(_contains_secret(k, secret) or _contains_secret(v, secret) for k, v in obj.items())
    if isinstance(obj, list):
        return any(_contains_secret(item, secret) for item in obj)
    return False


def _open_model_connection(
    scheme: str, host: str, port: int | None, timeout: float
) -> http.client.HTTPConnection:
    # Direct connections avoid environment proxies on loopback and never follow
    # a redirect to another endpoint.
    if scheme == "https":
        return http.client.HTTPSConnection(
            host, port, timeout=timeout, context=ssl.create_default_context()
        )
    return http.client.HTTPConnection(host, port, timeout=timeout)


def post_model_json(base_url: str, api_key: str | None, timeout: float, payload: dict[str, Any]) -> dict[str, Any]:
    """POST JSON to the validated model endpoint with thread-local keep-alive reuse.

    Pooling is disabled whenever SSLKEYLOGFILE is set. Replacing a CA bundle
    in-place inside SSL_CERT_DIR without changing the directory's metadata
    requires calling close_all_connections() to force fresh TLS contexts.
    """
    scheme, host, port, path = model_endpoint(base_url, api_key)
    keylog = os.environ.get("SSLKEYLOGFILE") if scheme == "https" else None
    allow_pool = not bool(keylog)
    headers = {
        "Content-Type": "application/json",
        "Connection": "keep-alive" if allow_pool else "close",
    }
    # Add credentials only on the verified TLS branch.
    if scheme == "https" and api_key is not None:
        headers["Authorization"] = f"Bearer {api_key}"
    body = json.dumps(payload).encode("utf-8")
    conn_key = (
        scheme,
        host,
        port,
        timeout,
        _path_fingerprint(os.environ.get("SSL_CERT_FILE")) if scheme == "https" else None,
        _path_fingerprint(os.environ.get("SSL_CERT_DIR")) if scheme == "https" else None,
        keylog,
    )

    # Check cached connection health BEFORE sending any bytes. Never retry a POST
    # after bytes may have been transmitted to avoid duplicating paid inference.
    cached_conn = getattr(_THREAD_LOCAL_HTTP, "conn", None)
    cached_key = getattr(_THREAD_LOCAL_HTTP, "key", None)
    if allow_pool and cached_conn is not None and cached_key == conn_key and _is_connection_idle_healthy(cached_conn):
        conn = cached_conn
        _THREAD_LOCAL_HTTP.conn = None
        _THREAD_LOCAL_HTTP.key = None
        with _OPEN_CONNECTIONS_LOCK:
            _OPEN_CONNECTIONS.discard(conn)
    else:
        close_thread_connection()
        conn = _open_model_connection(scheme, host, port, timeout)

    pooled = False
    try:
        try:
            conn.request("POST", path, body=body, headers=headers)
            response = conn.getresponse()
            try:
                status = response.status
                if not 200 <= status < 300:
                    raw = b""
                    keep_open = False
                else:
                    raw = response.read()
                    keep_open = allow_pool and not response.will_close
            finally:
                response.close()
        except (OSError, http.client.HTTPException):
            raise ValueError("Model connection or certificate verification failed") from None

        if not 200 <= status < 300:
            raise ValueError(f"Model returned HTTP {status}")

        if api_key and api_key.encode() in raw:
            raise ValueError("Model endpoint echoed a credential")
        try:
            data = json.loads(raw)
        except (json.JSONDecodeError, UnicodeDecodeError):
            raise ValueError("Model returned invalid JSON") from None
        if api_key and _contains_secret(data, api_key):
            raise ValueError("Model endpoint echoed a credential")

        if keep_open:
            _THREAD_LOCAL_HTTP.conn = conn
            _THREAD_LOCAL_HTTP.key = conn_key
            with _OPEN_CONNECTIONS_LOCK:
                _OPEN_CONNECTIONS.add(conn)
            pooled = True
        return data
    finally:
        if not pooled:
            _discard_connection(conn)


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

    data = post_model_json(base_url, api_key, timeout, payload)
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
    if api_key and _contains_secret(parsed, api_key):
        close_thread_connection()
        raise ValueError("Model endpoint echoed a credential")
    abilities = parsed.get("abilities")
    if not isinstance(abilities, list):
        raise ValueError("Model response 'abilities' is not a list")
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
        # An explicit empty cost is meaningful on a land with an Adventure.
        if isinstance(front.get("mana_cost"), str):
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
    tapped = conditional_land_tapped(oracle) if is_land else None
    fixed = fixed_tap_mana(card_json)
    choice = net_tap_choice(card_json) or implicit_mana(card_json)
    conflicts = contradicted_roles(card_json)
    cleaned: list[dict[str, Any]] = []
    for ab in abilities:
        if not isinstance(ab, dict):
            continue
        ab = dict(ab)
        kind = str(ab.get("kind", "")).strip().lower()
        role = ab.get("interaction_kind") if kind == "interaction" else kind
        if str(role).strip().capitalize() in conflicts:
            continue
        # A sole fixed output replaces any model guesses about colors and quantity.
        # Counters, cost reduction and unrelated library searches supply no mana.
        if kind == "mana_producer" and (fixed is not None or choice or not has_mana_evidence(card_json)):
            continue
        # Non-basic land ramp (Three Visits, Farseek, Skyshroud Claim) never mentions "basic"
        if kind == "ramp":
            if is_land:
                # Lands don't resolve spell Ramp in edh-sim; convert pure fetchlands to mana_producer
                continue
            if ab.get("basic_only") is True and not re.search(r"\bbasic\b", oracle):
                ab["basic_only"] = False
        if kind == "enters_tapped" and tapped is not None:
            continue
        cleaned.append(ab)
    if tapped:
        cleaned.append({"kind": "enters_tapped"})
    if fixed is not None:
        cleaned.extend(fixed)
    elif choice:
        cleaned.append(choice)
    for interaction in required_interactions(card_json):
        if not any(ability_to_sexp(ab) == f"(Interaction {interaction})" for ab in cleaned):
            cleaned.append({"kind": "interaction", "interaction_kind": interaction.lower()})
    # Ensure fetchlands that somehow slipped past fast-path still produce mana
    if (
        is_land
        and fetches_land(oracle)
        and not any(str(a.get("kind", "")).lower() == "mana_producer" for a in cleaned)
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
    try:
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
    finally:
        close_all_connections()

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
    parser = argparse.ArgumentParser(description="Compile Scryfall cards into edh-sim Card.t sexps",
                                     allow_abbrev=False)
    # Avoid argparse echoing the old inline secret in its invalid-argument error.
    if any(arg == "--api-key" or arg.startswith("--api-key=") for arg in sys.argv[1:]):
        parser.error("Use --api-key-env NAME instead of putting an API key on the command line")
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
        default="http://127.0.0.1:18655/v1",
        help="OpenAI-compatible HTTPS base URL (default: keyless http://127.0.0.1:18655/v1)",
    )
    parser.add_argument(
        "--model",
        default="NemoChonk-Nano-95B-A7B-Preview",
        help="Model ID served by TensorFold / OpenAI-compatible server (default: NemoChonk-Nano-95B-A7B-Preview)",
    )
    parser.add_argument("--api-key-env", metavar="NAME", help="Read an optional API key from this environment variable (HTTPS only)")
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
    args.api_key = None
    if not args.rules_only:
        if args.api_key_env is not None:
            args.api_key = os.environ.get(args.api_key_env)
            if not args.api_key:
                parser.error("The selected API key environment variable is missing or empty")
        try:
            model_endpoint(args.base_url, args.api_key)
        except ValueError as exc:
            parser.error(str(exc))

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
                if err is not None:
                    errors += 1
                    print(
                        f"Skipped {name!r} after classification failed ({err}). Retry with --resume.",
                        file=sys.stderr,
                        flush=True,
                    )
                elif out_fh is not None:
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
                        f"{tok_rate:.1f} tok/s, {errors} skipped, {elapsed:.1f}s elapsed)",
                        file=sys.stderr,
                        flush=True,
                    )
    finally:
        close_all_connections()
        if out_fh is not None:
            out_fh.close()

    elapsed = time.perf_counter() - t0
    if args.out:
        print(
            f"Compiled {done_count - errors} cards to {args.out} in {elapsed:.2f}s "
            f"({errors} skipped, {total_toks} completion tokens)",
            file=sys.stderr,
        )
    return 1 if errors else 0


if __name__ == "__main__":
    raise SystemExit(main())

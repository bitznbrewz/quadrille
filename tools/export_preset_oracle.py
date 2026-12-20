#!/usr/bin/env python3
"""Regenerate offline metadata for presets and import examples from the catalog audit snapshot."""

import argparse
import gzip
import json
from pathlib import Path

from export_playgroup_pod import ORACLE_GZ, REPO_ROOT, parse_decklist

OFFLINE_DECKS = [
    "examples/lesbian_mukbang",
    "examples/codie_ravenous_codex",
    "examples/circus_of_value",
    "ulalek_fused_atrocity",
    "zhulodok_void_gorger",
    "silverquill_the_disputant",
    "slimefoot_the_stowaway",
]
OUTPUT = REPO_ROOT / "data" / "preset_oracle.json"
ATTRACTIONS = REPO_ROOT / "data" / "preset_attractions.json"
FIELDS = "id layout name type_line mana_cost oracle_text cmc power toughness loyalty".split()


def project(card: dict) -> dict:
    result = {key: card[key] for key in FIELDS if key in card}
    if "attraction_lights" in card:
        # Name-based lookup can return a printing with different lights.
        # Keep the matching artwork even when overriding a cached variant.
        result.update(
            collector_number=card["collector_number"],
            attraction_lights=card["attraction_lights"],
        )
        if "image_uris" in card:
            result["image_uris"] = {
                key: card["image_uris"][key]
                for key in ("small", "normal", "large", "art_crop")
                if key in card["image_uris"]
            }
    if "card_faces" in card:
        result["card_faces"] = [project(face) for face in card["card_faces"]]
    return result


def generate(oracle: Path) -> str:
    needed = set()
    attractions = set()
    for deck in OFFLINE_DECKS:
        extra = {}
        commanders, board = parse_decklist(REPO_ROOT / "decks" / f"{deck}.txt", auxiliary=extra)
        rides = [name for count, name in extra.get("attractions", []) for _ in range(count)]
        if rides and (len(rides) < 10 or len(set(rides)) != len(rides)):
            raise ValueError(f"{deck} needs at least ten distinct singleton Attractions")
        attractions.update(rides)
        needed.update(name for entries in extra.values() for _, name in entries)
        if len(commanders) + sum(n for n, _ in board) != 100:
            raise ValueError(f"{deck} must contain exactly 100 cards")
        needed.update(name.partition(" // ")[0] for name in commanders + [name for _, name in board])
    # The Oracle dump normally selects one printing per name, but the
    # printing is part of the rules for an Attraction. Refuse drift on a
    # bulk refresh rather than matching the wrong light pattern by name.
    rows = json.loads(ATTRACTIONS.read_text(encoding="utf-8"))
    pinned = {row["name"]: row for row in rows}
    if len(pinned) != len(rows) or pinned.keys() != attractions:
        raise ValueError("Pinned Attraction printings must match the bundled decks")
    cards = {}
    with gzip.open(oracle, "rt", encoding="utf-8") as bulk:
        for line in bulk:
            card = json.loads(line)
            front = card["name"].partition(" // ")[0]
            if front in needed and card["legalities"]["commander"] == "legal":
                if front in pinned:
                    expected = pinned[front]
                    if card["id"] != expected["id"]:
                        continue
                    if any(card.get(k) != v for k, v in expected.items()):
                        raise ValueError(f"Unexpected printing data for {front}")
                if front in cards:
                    raise ValueError(f"Ambiguous Commander card {front}")
                if (front in attractions) != ("attraction_lights" in card):
                    raise ValueError(f"Unexpected Attraction section for {front}")
                cards[front] = project(card)
    missing = needed - cards.keys()
    if missing:
        raise ValueError(f"Missing cards {sorted(missing)}")
    rows = (json.dumps(cards[name], ensure_ascii=False, separators=(",", ":")) for name in sorted(cards))
    return "[\n" + ",\n".join(rows) + "\n]\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--oracle", type=Path, default=ORACLE_GZ)
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args()
    expected = generate(args.oracle)
    if args.check:
        if OUTPUT.read_text(encoding="utf-8") != expected:
            parser.error(f"{OUTPUT.name} is stale. Regenerate with {Path(__file__).name}.")
    else:
        OUTPUT.write_text(expected, encoding="utf-8")


if __name__ == "__main__":
    main()

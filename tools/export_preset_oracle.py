#!/usr/bin/env python3
"""Regenerate the server's offline preset metadata from the catalog audit snapshot."""

import argparse
import gzip
import json
from pathlib import Path

from export_playgroup_pod import ORACLE_GZ, REPO_ROOT, parse_decklist

PRESETS = ["lesbian_mukbang", "codie_ravenous_codex"]
OUTPUT = REPO_ROOT / "data" / "preset_oracle.json"
FIELDS = "id layout name type_line mana_cost oracle_text cmc power toughness loyalty".split()


def project(card: dict) -> dict:
    result = {key: card[key] for key in FIELDS if key in card}
    if "card_faces" in card:
        result["card_faces"] = [project(face) for face in card["card_faces"]]
    return result


def generate(oracle: Path) -> str:
    needed = set()
    for preset in PRESETS:
        commanders, board = parse_decklist(REPO_ROOT / "decks" / f"{preset}.txt")
        if len(commanders) + sum(n for n, _ in board) != 100:
            raise ValueError(f"{preset} must contain exactly 100 cards")
        needed.update(name.partition(" // ")[0] for name in commanders + [name for _, name in board])
    cards = {}
    with gzip.open(oracle, "rt", encoding="utf-8") as bulk:
        for line in bulk:
            card = json.loads(line)
            front = card["name"].partition(" // ")[0]
            if front in needed and card["legalities"]["commander"] == "legal":
                if front in cards:
                    raise ValueError(f"Ambiguous Commander card {front}")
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

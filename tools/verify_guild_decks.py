#!/usr/bin/env python3
"""Audit the four guild decks against live Scryfall and optionally export a pod.

    python3 tools/verify_guild_decks.py --write-pod /tmp/guilds.json
    opam exec --switch=oxcaml -- dune exec quadrille -- pod sim \
        -pod-file /tmp/guilds.json -verify-replays

This opt-in network check is separate from the offline dune tests.
"""

from __future__ import annotations

import argparse
import json
import re
import time
import urllib.request
from collections import Counter
from pathlib import Path

from export_playgroup_pod import REPO_ROOT, to_oracle_card

DECKS = {
    "grand_arbiter_azorius_control": "WU",
    "aurelia_boros_aggro": "RW",
    "meren_golgari_attrition": "BG",
    "ruric_thar_gruul_stompy": "RG",
}
BASICS = {"Plains", "Island", "Swamp", "Mountain", "Forest", "Wastes"}


def read_deck(path: Path) -> list[str]:
    """Read the strict Commander:/Deck: format of the shipped text files."""
    lines = [
        line.strip()
        for line in path.read_text(encoding="utf-8").splitlines()
        if line.strip() and not line.lstrip().startswith("//")
    ]
    if len(lines) < 4 or lines[0] != "Commander:" or lines[2] != "Deck:":
        raise ValueError(f"{path}: expected one commander followed by Deck:")
    cards = []
    for line in [lines[1], *lines[3:]]:
        match = re.fullmatch(r"([1-9][0-9]?) (\S.*)", line)
        if not match or (not cards and match[1] != "1"):
            raise ValueError(f"{path}: invalid card line {line!r}")
        cards.extend([match[2]] * int(match[1]))
    if len(cards) != 100:
        raise ValueError(f"{path}: expected 100 cards, found {len(cards)}")
    for name, count in Counter(cards).items():
        if count > 1 and name not in BASICS:
            raise ValueError(f"{path}: {count} copies of {name}")
    return cards


def collection(names: list[str]) -> dict[str, dict]:
    cards = {}
    # Scryfall accepts up to 75 identifiers per collection request.
    for offset in range(0, len(names), 75):
        if offset:
            time.sleep(0.15)
        batch = names[offset : offset + 75]
        request = urllib.request.Request(
            "https://api.scryfall.com/cards/collection",
            data=json.dumps({"identifiers": [{"name": n} for n in batch]}).encode(),
            headers={
                "User-Agent": "Quadrille-Commander-Audit/1.0",
                "Content-Type": "application/json",
                "Accept": "application/json",
            },
        )
        with urllib.request.urlopen(request, timeout=45) as response:
            result = json.load(response)
        if result["not_found"]:
            raise ValueError(f"Scryfall could not find {result['not_found']}")
        received = {card["name"]: card for card in result["data"]}
        if received.keys() != set(batch):
            raise ValueError(f"Scryfall name mismatch: {sorted(set(batch) ^ received.keys())}")
        for name, card in received.items():
            if card["legalities"]["commander"] != "legal":
                raise ValueError(f"{name} is not Commander legal")
            images = card.get("image_uris")
            if not images and card.get("card_faces"):
                images = card["card_faces"][0].get("image_uris")
            if not images or not images.get("normal") or card["image_status"] in {"missing", "placeholder"}:
                raise ValueError(f"{name} is missing Scryfall art")
        cards.update(received)
    return cards


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--write-pod", type=Path, help="save the verified pod for quadrille pod sim")
    args = parser.parse_args()
    decks = {key: read_deck(REPO_ROOT / "decks" / f"{key}.txt") for key in DECKS}
    cards = collection(sorted({name for deck in decks.values() for name in deck}))
    pod = []
    for seat, (key, names) in enumerate(decks.items()):
        commander = cards[names[0]]
        identity = set(commander["color_identity"])
        if "Legendary Creature" not in commander["type_line"] or identity != set(DECKS[key]):
            raise ValueError(f"{key}: expected a {DECKS[key]} legendary creature commander")
        for name in names:
            if not set(cards[name]["color_identity"]) <= identity:
                raise ValueError(f"{name} is outside {names[0]}'s color identity")
        lands = sum("Land" in cards[name]["type_line"] for name in names[1:])
        print(f"{names[0]}: 1 + 99, {len(set(names))} unique, {lands} lands")
        if args.write_pod:
            pod.append([f"Seat_{seat}", {
                "name": key,
                "commander": to_oracle_card(commander),
                "mainboard": [to_oracle_card(cards[n]) for n in names[1:]],
                "primer": "",
            }])
    print(f"Verified {len(cards)} unique cards across {len(decks)} decks.")
    if args.write_pod:
        args.write_pod.write_text(json.dumps(pod, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")


if __name__ == "__main__":
    main()

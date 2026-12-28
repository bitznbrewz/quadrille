#!/usr/bin/env python3
"""Export 4 real Commander decks from mtg-deckbuilding using the local Scryfall
oracle-cards.jsonl.gz dataset into data/playgroup_pod.json matching
Quadrille's OCaml Yojson schema."""

from __future__ import annotations

import gzip
import json
import os
import re
import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parent.parent
DECKS_ROOT = Path(
    os.environ.get("MTG_DECKBUILDING_DIR", str(REPO_ROOT.parent / "mtg-deckbuilding"))
)
ORACLE_GZ = REPO_ROOT / "data" / "oracle-cards.jsonl.gz"
OUT_PATH = REPO_ROOT / "data" / "playgroup_pod.json"

POD_SPEC = [
    (
        "Seat_0",
        "zedruu-the-greathearted",
        "Zedruu Group Hug & Politics",
        "Jeskai Group Hug & Politics led by Zedruu the Greathearted. Play symmetrical draw/hug pieces (Howling Mine, Font of Mythos, Dictate of Kruphix, Kami of the Crescent Moon) and pillowfort (Propaganda, Ghostly Prison), negotiate aggressively so opponents attack each other instead of you, break parity with Smothering Tithe / Consecrated Sphinx / Psychosis Crawler, and close out late.",
    ),
    (
        "Seat_1",
        "liesa-shroud-of-dusk",
        "Liesa Orzhov Life Manipulation",
        "Orzhov Life Manipulation led by Liesa, Shroud of Dusk. Bleed the whole table with Liesa's 2-life spell tax, Kambal, Gray Merchant, Suture Priest, and Scrawling Crawler; leverage lifelink and life-as-a-resource draw; assemble Exquisite Blood + Sanguine Bond or lethal Liesa commander damage while keeping wipes/removal for runaway boards.",
    ),
    (
        "Seat_2",
        "ghyrson-starn-kelermorph",
        "Ghyrson Starn Izzet Pingers",
        "Izzet Spellslinger Pingers led by Ghyrson Starn, Kelermorph. Deploy 1-damage spell pingers (Firebrand Archer, Kessig Flamebreather, Electrostatic Field, Erebor Flamesmith, Thermo-Alchemist) and land Ghyrson so every 1-damage ping hits for 3. Protect Ghyrson with counterspells, draw off cantrips/Curiosity, and burn out the table before control stabilizes.",
    ),
    (
        "Seat_3",
        "golbez-crystal-collector",
        "Golbez Dimir Artifacts",
        "Dimir Artifacts Control/Burn led by Golbez, Crystal Collector. Ramp with artifact mana rocks (Sol Ring, Signets, Talismans, Ancient Tomb), hold up Dimir countermagic and spot removal (Counterspell, Negate, Go for the Throat, Toxic Deluge), flood the board with artifacts to turn on Golbez's end-step drain, and close with big artifact beaters.",
    ),
]

COLOR_MAP = {"W": "W", "U": "U", "B": "B", "R": "R", "G": "G"}
VALID_KEYWORDS = {
    "flying": "Flying",
    "first strike": "First_strike",
    "deathtouch": "Deathtouch",
    "trample": "Trample",
    "lifelink": "Lifelink",
    "vigilance": "Vigilance",
    "haste": "Haste",
    "reach": "Reach",
    "flash": "Flash",
    "indestructible": "Indestructible",
}
VALID_TYPES = {
    "Land": "Land",
    "Creature": "Creature",
    "Artifact": "Artifact",
    "Enchantment": "Enchantment",
    "Instant": "Instant",
    "Sorcery": "Sorcery",
}


def parse_decklist(path: Path, *, auxiliary: dict[str, list[tuple[int, str]]] | None = None) -> tuple[list[str], list[tuple[int, str]]]:
    # The deck loader validates pairing and combined color identity with
    # actual Oracle metadata. Retain both names and their physical order.
    commanders: list[str] = []
    cards: list[tuple[int, str]] = []
    in_commander = False
    destination = cards
    for raw in path.read_text(encoding="utf-8").splitlines():
        line = raw.strip()
        if not line:
            continue
        if line.startswith("//") or line.endswith(":"):
            section = line.removeprefix("//").strip().rstrip(":").casefold()
            if section in {"attractions", "sideboard", "wishboard"}:
                if auxiliary is None:
                    raise ValueError(f"{path}: unexpected {section} section")
                destination = auxiliary.setdefault(section, [])
            elif section in {"deck", "mainboard"}:
                destination = cards
            in_commander = bool(re.fullmatch(r"commanders?(?:\s*\(\d+\))?", section))
            continue
        m = re.match(r"^(\d+)\s+(.+)$", line)
        if not m:
            if in_commander:
                raise ValueError(f"{path}: invalid commander entry {line!r}")
            continue
        qty = int(m.group(1))
        name = m.group(2).strip()
        if in_commander:
            if len(commanders) >= 2 or qty != 1 or name.casefold() in {c.casefold() for c in commanders}:
                raise ValueError(f"{path}: expected one or two distinct commanders, one copy each")
            commanders.append(name)
        else:
            destination.append((qty, name))
    if not commanders:
        raise ValueError(f"No commander found in {path}")
    return commanders, cards


def parse_mana_cost(mana_str: str) -> dict:
    generic = 0
    colored: list[str] = []
    for sym in re.findall(r"\{([^}]+)\}", mana_str or ""):
        if sym.isdigit():
            generic += int(sym)
        elif sym in COLOR_MAP:
            colored.append(COLOR_MAP[sym])
        elif "/" in sym:
            # Hybrid or Phyrexian: pick first valid color or 1 generic
            parts = sym.split("/")
            picked = next((COLOR_MAP[p] for p in parts if p in COLOR_MAP), None)
            if picked:
                colored.append(picked)
            else:
                generic += 1
        elif sym == "C":
            generic += 1
        # X contributes 0 to base cost
    return {"generic": generic, "colored": colored}


def parse_pt(val: str | None) -> int | None:
    if val is None:
        return None
    try:
        return int(val)
    except ValueError:
        return 2  # * / X creatures approximated as 2 base


def classify_effect(card: dict, types: list[str], oracle_text: str) -> list | str:
    low = oracle_text.lower()
    produced = [COLOR_MAP[c] for c in card.get("produced_mana", []) if c in COLOR_MAP]
    if "Land" in types:
        if "add one mana of any color" in low or ("search your library" in low and "land" in low):
            cols = ["W", "U", "B", "R", "G"]
        elif produced:
            cols = produced
        else:
            cols = []
        return ["Basic_or_dual_land", cols]

    # Mana rocks / dorks
    if ("Artifact" in types or "Creature" in types) and "{t}: add" in low:
        amount = 2 if "{c}{c}" in low or "two mana" in low else 1
        if "any color" in low or "color identity" in low:
            cols = ["W", "U", "B", "R", "G"]
        else:
            cols = produced
        return ["Mana_rock", {"produces": cols, "amount": amount}]

    # Counterspells (distinguish noncreature-only counters like Swan Song, Negate, Offer, Fierce Guardianship)
    if "Instant" in types and "counter target" in low:
        noncreature_only = any(
            p in low
            for p in [
                "target noncreature",
                "target instant, sorcery, or enchantment",
                "target instant or sorcery",
            ]
        )
        return ["Counter_target_spell", {"noncreature_only": noncreature_only}]

    # Board wipes
    if ("destroy all creatures" in low or "all creatures get -" in low or "exile all" in low or "return each nonland permanent" in low) and ("Sorcery" in types or "Instant" in types):
        return "Board_wipe_creatures"

    # Targeted removal
    if ("Instant" in types or "Sorcery" in types) and any(
        p in low
        for p in [
            "exile target creature",
            "destroy target creature",
            "destroy target nonland permanent",
            "exile target nonland permanent",
            "exile target artifact",
            "destroy target artifact",
            "return target nonland permanent",
            "return target spell or nonland",
        ]
    ):
        creatures_only = "target creature" in low and "nonland permanent" not in low
        return ["Destroy_target_permanent", {"nonland_only": True, "creatures_only": creatures_only}]

    # Direct burn / ping spells
    if "Instant" in types or "Sorcery" in types:
        m_dmg = re.search(r"deals?\s+(\d+)\s+damage", low)
        if m_dmg:
            amt = int(m_dmg.group(1))
            can_player = "any target" in low or "each opponent" in low or "target player" in low or "each player" in low
            return ["Direct_damage", {"amount": amt, "can_target_player": can_player}]
        if "draw three" in low or "draw 3" in low:
            return ["Draw_cards", 3]
        if "draw two" in low or "draw 2" in low or "draw a card" in low:
            amt = 2 if ("draw two" in low or "draw 2" in low) else 1
            return ["Draw_cards", amt]
        if "gain" in low and "life" in low:
            return ["Gain_life", 4]

    # Creatures with genuine ETB triggers (avoid matching end-step triggers like Golbez!)
    if "Creature" in types:
        if ("when " in low and "enters" in low) and "draw" in low and "end step" not in low:
            return ["Etb_draw", 1]
        if ("when " in low and "enters" in low) and ("each opponent loses" in low or ("deals" in low and "each opponent" in low)) and "end step" not in low:
            return ["Etb_damage_each_opponent", 3]
        if ("when " in low and "enters" in low) and ("destroy target creature" in low or "exile target" in low):
            return "Etb_destroy_target_creature"
        return "Vanilla_creature"

    return "External"


def to_oracle_card(scry: dict, force_land: bool = False) -> dict:
    # An Adventure's top-level cost combines the two faces. Outside the stack
    # the primary face supplies all characteristics except color identity.
    face = scry
    if "card_faces" in scry and scry["card_faces"]:
        if scry.get("layout") == "adventure" or not (scry.get("oracle_text") or scry.get("mana_cost")):
            face = scry["card_faces"][0]
        # For MDFC lands put in the MDFC lands section, still keep front face or land side
        if force_land and len(scry["card_faces"]) > 1 and "Land" in scry["card_faces"][1].get("type_line", ""):
            face = scry["card_faces"][1]

    name = scry["name"].split(" // ")[0].strip()
    type_line = face.get("type_line") or scry.get("type_line", "")
    front_type = type_line.split("—")[0].strip()
    is_legendary = "Legendary" in front_type
    types = [VALID_TYPES[t] for t in front_type.split() if t in VALID_TYPES]
    if not types:
        types = ["Artifact"]
    oracle_text = (face.get("oracle_text") or scry.get("oracle_text") or "").replace("\n", " ").strip()
    if not oracle_text and "card_faces" in scry and scry["card_faces"]:
        # Split/adventure/DFC cards can store face text on card_faces[0] even when top-level
        # mana_cost is populated (e.g. Revival // Revenge).
        oracle_text = (scry["card_faces"][0].get("oracle_text") or "").replace("\n", " ").strip()
    if not oracle_text and "Land" not in types and "Creature" not in types:
        print(f"WARNING: empty oracle_text for nonland noncreature {name!r}", file=sys.stderr)
    mana_cost = parse_mana_cost(face.get("mana_cost", ""))
    color_identity = [COLOR_MAP[c] for c in scry.get("color_identity", []) if c in COLOR_MAP]
    kws = []
    for kw in scry.get("keywords", []):
        mapped = VALID_KEYWORDS.get(kw.lower())
        if mapped and mapped not in kws:
            kws.append(mapped)
    power = parse_pt(face.get("power") if "Creature" in types else None)
    toughness = parse_pt(face.get("toughness") if "Creature" in types else None)
    # Classify against full oracle text (never clip before classification or drop offline text;
    # presentation boundaries shorten text individually when needed).
    effect_spec = classify_effect(scry, types, oracle_text)
    return {
        "name": name,
        "mana_cost": mana_cost,
        "types": types,
        "is_legendary": is_legendary,
        "color_identity": color_identity,
        "oracle_text": oracle_text,
        "power": power,
        "toughness": toughness,
        "keywords": kws,
        "effect_spec": effect_spec,
    }


def main() -> None:
    # Collect all needed card names across the 4 decks
    parsed_decks = []
    needed_names: set[str] = set()
    for seat, folder, deck_name, primer in POD_SPEC:
        commanders, cards = parse_decklist(DECKS_ROOT / folder / "decklist.txt")
        parsed_decks.append((seat, deck_name, primer, commanders, cards))
        for cmd in commanders:
            needed_names.add(cmd.lower())
            needed_names.add(cmd.split(" // ")[0].strip().lower())
        for _, cname in cards:
            needed_names.add(cname.lower())
            needed_names.add(cname.split(" // ")[0].strip().lower())

    print(f"Scanning {ORACLE_GZ} for {len(needed_names)} unique card names...")
    by_name: dict[str, dict] = {}
    skip_layouts = {"art_series", "token", "double_faced_token", "emblem", "memorabilia"}
    with gzip.open(ORACLE_GZ, "rt", encoding="utf-8") as fh:
        for line in fh:
            obj = json.loads(line)
            if obj.get("layout") in skip_layouts or obj.get("set_type") == "memorabilia":
                continue
            if obj.get("legalities", {}).get("commander") != "legal":
                continue
            full = obj.get("name", "").strip().lower()
            front = full.split(" // ")[0].strip()
            if full in needed_names and full not in by_name:
                by_name[full] = obj
            if front in needed_names and front not in by_name:
                by_name[front] = obj

    missing: list[str] = []
    out_pod = []
    for seat, deck_name, primer, commanders, cards in parsed_decks:
        leaders = []
        for cmd in commanders:
            cmd_scry = by_name.get(cmd.lower()) or by_name.get(cmd.split(" // ")[0].strip().lower())
            if not cmd_scry:
                missing.append(cmd)
                continue
            leader = to_oracle_card(cmd_scry)
            if len(commanders) == 2:
                # Abilities such as Doctor's companion can occur beyond the
                # display excerpt. Use complete front-face rules and subtypes.
                face = (cmd_scry.get("card_faces") or [cmd_scry])[0]
                leader["oracle_text"] = face.get("oracle_text", "")
                leader["subtypes"] = face["type_line"].partition("—")[2].split()
            leaders.append(leader)
        if len(leaders) != len(commanders):
            continue
        mainboard = []
        for qty, cname in cards:
            scry = by_name.get(cname.lower()) or by_name.get(cname.split(" // ")[0].strip().lower())
            if not scry:
                missing.append(cname)
                continue
            card_obj = to_oracle_card(scry)
            for _ in range(qty):
                mainboard.append(card_obj)
        out_pod.append([
            seat,
            {
                "name": deck_name,
                "commander": leaders[0],
                **({"partner": leaders[1]} if len(leaders) == 2 else {}),
                "mainboard": mainboard,
                "primer": primer,
            },
        ])
        print(f"  {seat}: {deck_name} — Commander={' & '.join(commanders)}, mainboard={len(mainboard)} cards")

    if missing:
        raise SystemExit(f"Missing cards in Scryfall cache: {missing}")

    OUT_PATH.parent.mkdir(parents=True, exist_ok=True)
    OUT_PATH.write_text(json.dumps(out_pod, indent=2), encoding="utf-8")
    print(f"Wrote {OUT_PATH} ({OUT_PATH.stat().st_size / 1024:.1f} KB)")


if __name__ == "__main__":
    main()

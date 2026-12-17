#!/usr/bin/env python3
"""Semantic & pod-coverage auditor for Quadrille .sexp card catalogs.

Cross-checks every card in a compiled .sexp catalog against Scryfall's ground-truth
oracle text to catch semantic tagging bugs (e.g., fetchlands tagged as Ramp without
Mana_producer, non-basic ramp marked basic_only, hallucinated mana producers,
missed tap-for-mana lands, missed counterspells, shock/bond lands marked tapped),
and/or audits catalog coverage across all seats in a Quadrille pod JSON file.

Usage:
  python3 tools/audit_catalog.py catalogs/edh_staples.sexp --pod data/playgroup_pod.json
  python3 tools/audit_catalog.py catalogs/edh_staples.sexp --complete
  python3 tools/audit_catalog.py catalogs/edh_staples.sexp --scryfall data/oracle-cards.jsonl.gz
  python3 tools/audit_catalog.py catalogs/edh_staples.sexp --scryfall data/oracle-cards.jsonl.gz --fix
"""

from __future__ import annotations

import argparse
import csv
import hashlib
import json
import re
import sys
from pathlib import Path
from typing import Any

# Reuse Scryfall loader & normalizer from compile_catalog
sys.path.insert(0, str(Path(__file__).resolve().parent))
import compile_catalog as cc  # noqa: E402


def parse_sexp_name(line: str) -> str | None:
    m = re.match(r'^\(\(name\s+(?:"((?:\\.|[^"])*)"|([^\s()]+))\)', line.strip())
    if not m:
        return None
    raw = m.group(1) if m.group(1) is not None else m.group(2)
    return raw.replace('\\"', '"').replace("\\\\", "\\")


def repair_land_ramp(card: dict[str, Any], abilities: str) -> str:
    """Remove a spell-only Ramp tag without overwriting unrelated abilities."""
    remaining = re.sub(
        r"\(Ramp \(lands_fetched \d+\) \(tapped (?:true|false)\) "
        r"\(basic_only (?:true|false)\) \(to_hand \d+\)\)", "", abilities
    ).strip()
    if "(Mana_producer " not in remaining:
        # Only restore mana when the compiler can establish its source.
        base, _ = cc.deterministic_abilities(card)
        for ability in cc.sanitize_abilities(card, base):
            if ability["kind"] in ("mana_producer", "enters_tapped"):
                tag = cc.ability_to_sexp(ability)
                if tag and tag not in remaining:
                    remaining += " " + tag
    return " ".join(remaining.split())


def reviewed_extremes(path: Path) -> set[tuple[str, str, str]]:
    """Require a review note and bind each decision to one card, text and exact tags."""
    reviewed = set()
    with path.open(encoding="utf-8", newline="") as f:
        for row in csv.DictReader(f):
            key = row["oracle_id"], row["oracle_sha256"], row["ability"]
            if not all(key) or not row["reason"].strip() or key in reviewed:
                raise ValueError(f"Missing or duplicated review in {path}: {key}")
            reviewed.add(key)
    return reviewed


def large_outputs(abilities: str) -> list[str]:
    """The simulator adds simultaneous outputs, including separate fixed colors."""
    outputs = []
    for pattern, threshold in (
        (r"\(Card_draw (\d+)\)", 7),
        (r"\(Mana_producer .*?\(amount (\d+)\)\)", 5),
    ):
        effects = list(re.finditer(pattern, abilities))
        if sum(int(m[1]) for m in effects) > threshold:
            outputs.append(" ".join(m[0] for m in effects))
    return outputs


def audit(
    sexp_path: Path, scryfall_path: Path, *, fix: bool, complete: bool = False,
    reviews: Path | None = None,
) -> int:
    raw_cards = cc.load_scryfall_bulk(scryfall_path)
    pending = reviewed_extremes(reviews) if reviews else set()
    audited_ids: set[str] = set()
    matched_reviews = 0
    oracle_by_name: dict[str, dict[str, Any]] = {}
    source_collisions: set[str] = set()
    for c in raw_cards:
        if c.get("legalities", {}).get("commander") == "legal":
            fn = c["name"].split("//")[0].strip().lower()
            if fn not in oracle_by_name:
                oracle_by_name[fn] = cc.normalize_scryfall_card(c)
            elif c.get("oracle_id") != oracle_by_name[fn].get("oracle_id"):
                source_collisions.add(fn)

    lines = sexp_path.read_text(encoding="utf-8").splitlines()
    stats = {
        "total": 0,
        "with_abilities": 0,
        "mana": 0,
        "ramp": 0,
        "draw": 0,
        "tutor": 0,
        "interaction": 0,
        "tapped": 0,
    }
    flags: dict[str, list[tuple[str, str]]] = {
        "ambiguous_source": [],
        "malformed_entry": [],
        "unknown_entry": [],
        "duplicate_entry": [],
        "missing_entry": [],
        "metadata_mismatch": [],
        "hallucinated_mana": [],
        "incorrect_tap_output": [],
        "contradicted_role": [],
        "missed_tap_add_mana_land": [],
        "conditional_land_entry": [],
        "nonbasic_ramp_marked_basic_only": [],
        "land_with_ramp": [],
        "empty_ramp": [],
        "missed_counterspell": [],
        "missed_interaction": [],
        "extreme_values": [],
        "stale_review": [],
    }
    fixed_lines: list[str] = []
    fixes_applied = 0
    seen: set[str] = set()
    if complete:
        flags["ambiguous_source"].extend((key, "Multiple Oracle IDs") for key in sorted(source_collisions))

    for lineno, line in enumerate(lines, 1):
        if not line.strip():
            fixed_lines.append(line)
            continue
        name = parse_sexp_name(line)
        before, field, rest = line.partition(" (abilities (")
        abilities, end, after = rest.partition(")) (power ")
        if not name or not field or not end:
            if complete:
                flags["malformed_entry"].append((f"line {lineno}", "Expected a compiled card record"))
            fixed_lines.append(line)
            continue
        key = name.lower()
        c = oracle_by_name.get(key, {})
        if complete:
            if key in seen:
                flags["duplicate_entry"].append((name, f"line {lineno}"))
            seen.add(key)
            if not c:
                flags["unknown_entry"].append((name, f"line {lineno}"))
            elif before + field + end + after != cc.card_to_sexp(c, []):
                flags["metadata_mismatch"].append((name, f"line {lineno}"))
        if not c:
            fixed_lines.append(line)
            continue
        oracle = c.get("oracle_text") or ""
        if pending:
            audited_ids.add(c.get("oracle_id", ""))
        olow = oracle.lower()
        tline = c.get("type_line", "")
        is_land = "Land" in cc.parse_type_line(tline)[1]

        # Auto-fix deterministic invariants if requested
        nonbasic_search = "search your library" in olow and not re.search(r"\bbasic\b", olow)
        if fix and is_land and "(Ramp " in abilities:
            abilities = repair_land_ramp(c, abilities)
        elif fix and nonbasic_search and "(Ramp " in abilities:
            abilities = abilities.replace("(basic_only true)", "(basic_only false)")
        cur_line = before + field + abilities + end + after
        if cur_line != line:
            fixes_applied += 1

        fixed_lines.append(cur_line)

        stats["total"] += 1
        has_mana = "(Mana_producer " in abilities
        has_ramp = "(Ramp " in abilities
        has_draw = "(Card_draw " in abilities or "(Landfall_draw " in abilities
        has_tutor = "(Tutor " in abilities
        has_inter = "(Interaction " in abilities
        has_tapped = bool(re.search(r"\bEnters_tapped\b", abilities))
        if abilities:
            stats["with_abilities"] += 1
        stats["mana"] += int(has_mana)
        stats["ramp"] += int(has_ramp)
        stats["draw"] += int(has_draw)
        stats["tutor"] += int(has_tutor)
        stats["interaction"] += int(has_inter)
        stats["tapped"] += int(has_tapped)

        snippet = oracle[:85].replace("\n", " ")
        fixed = cc.fixed_tap_mana(c)
        if fixed is not None and (
            abilities.count("(Mana_producer ") != len(fixed)
            or any(cc.ability_to_sexp(ab) not in abilities for ab in fixed)
        ):
            flags["incorrect_tap_output"].append((name, snippet))
        if choice := cc.net_tap_choice(c) or cc.implicit_mana(c):
            # A Choice is independent of color order.
            reverse = dict(choice, produces="/".join(reversed(choice["produces"].split("/"))))
            if abilities.count("(Mana_producer ") != 1 or not any(
                cc.ability_to_sexp(ab) in abilities for ab in (choice, reverse)
            ):
                flags["incorrect_tap_output"].append((name, snippet))
        for role, reason in cc.contradicted_roles(c).items():
            if re.search(rf"\b{re.escape(role)}\b", abilities):
                flags["contradicted_role"].append((name, f"{role} - {reason}"))
        if has_mana and not cc.has_mana_evidence(c):
            flags["hallucinated_mana"].append((name, snippet))
        if is_land and "{t}: add" in olow and not has_mana:
            flags["missed_tap_add_mana_land"].append((name, snippet))
        entry = cc.conditional_land_tapped(olow) if is_land else None
        dual = cc.dual_land_abilities(name, oracle) if is_land else None
        if dual and any(cc.ability_to_sexp(ab) not in abilities for ab in dual):
            flags["conditional_land_entry"].append((name, snippet))
        elif entry is not None and has_tapped != entry:
            flags["conditional_land_entry"].append((name, snippet))
        if has_ramp and "(basic_only true)" in abilities and nonbasic_search:
            flags["nonbasic_ramp_marked_basic_only"].append((name, snippet))
        if is_land and has_ramp:
            flags["land_with_ramp"].append((name, snippet))
        if re.search(
            r"\(Ramp \(lands_fetched 0\) \(tapped (?:true|false)\) "
            r"\(basic_only (?:true|false)\) \(to_hand 0\)\)", abilities
        ):
            flags["empty_ramp"].append((name, "No lands enter play or go to hand"))
        # Countering your own spell as a drawback (e.g. Goblin Artisans)
        # does not let you counter an opponent's spell.
        if "(Interaction Counterspell)" not in abilities and re.search(
            r"\bcounter target (?!(?:\w+ )?(?:spell|ability) you control\b)", olow
        ):
            flags["missed_counterspell"].append((name, snippet))
        for role, reason in cc.required_interactions(c).items():
            if f"(Interaction {role})" not in abilities:
                flags["missed_interaction"].append((name, f"{role} - {reason}"))
        for output in large_outputs(abilities):
            key = c.get("oracle_id", ""), hashlib.sha256(oracle.encode()).hexdigest(), output
            if key in pending:
                pending.remove(key)
                matched_reviews += 1
            else:
                flags["extreme_values"].append((name, output))

    if complete:
        for key in sorted(oracle_by_name.keys() - seen):
            flags["missing_entry"].append((oracle_by_name[key]["name"], "Missing Commander-legal card"))
    for oracle_id, _, ability in sorted(pending):
        if complete or oracle_id in audited_ids:
            flags["stale_review"].append((oracle_id, ability))

    if fix and fixes_applied > 0:
        sexp_path.write_text("\n".join(fixed_lines) + "\n", encoding="utf-8")
        print(f"Applied {fixes_applied} deterministic semantic fixes to {sexp_path}\n")

    print(f"Semantic Audit Report: {sexp_path}")
    print(f"  Total cards:      {stats['total']}")
    print(f"  With abilities:   {stats['with_abilities']} ({100.0 * stats['with_abilities'] / max(1, stats['total']):.1f}%)")
    print(
        f"  Tag breakdown:    mana={stats['mana']}, ramp={stats['ramp']}, "
        f"draw={stats['draw']}, tutor={stats['tutor']}, inter={stats['interaction']}, tapped={stats['tapped']}"
    )
    total_flags = sum(len(v) for v in flags.values())
    if reviews:
        print(f"  Reviewed outliers: {matched_reviews}")
    print(f"  Flagged issues:   {total_flags}")
    for kind, items in flags.items():
        if items:
            print(f"\n  [{kind}] ({len(items)}):")
            for name, detail in items[:15]:
                print(f"    - {name}: {detail}")
    return 0 if total_flags == 0 else 1


def audit_pod(sexp_path: Path, pod_path: Path) -> int:
    sexp_by_name: dict[str, str] = {}
    for line in sexp_path.read_text(encoding="utf-8").splitlines():
        if not line.strip():
            continue
        name = parse_sexp_name(line)
        if name:
            sexp_by_name[name.lower()] = line.strip()

    pod = json.loads(pod_path.read_text(encoding="utf-8"))
    total_cards = 0
    total_hits = 0
    all_missing: set[str] = set()
    all_unclassified: set[str] = set()
    all_land_flags: set[str] = set()

    print(f"Pod Catalog Coverage Report: {pod_path} vs {sexp_path} ({len(sexp_by_name)} indexed)")
    for seat_name, deck in pod:
        cards = [deck["commander"]] + deck["mainboard"]
        hits = 0
        missing: set[str] = set()
        unclassified: set[str] = set()
        land_flags: set[str] = set()
        for card in cards:
            total_cards += 1
            cname = card["name"]
            key = cname.lower()
            front = cname.split("//")[0].strip().lower()
            line = sexp_by_name.get(key) or sexp_by_name.get(front)
            if line is None:
                missing.add(cname)
                all_missing.add(cname)
            else:
                hits += 1
                total_hits += 1
                if "(abilities ())" in line:
                    unclassified.add(cname)
                    all_unclassified.add(cname)
                if re.search(r"\(card_types \([^)]*\bLand\b", line) and "(Mana_producer " not in line:
                    land_flags.add(cname)
                    all_land_flags.add(cname)
        pct = 100.0 * hits / max(1, len(cards))
        print(
            f"  [{seat_name}] {deck['name']}: {hits}/{len(cards)} ({pct:.1f}%) | "
            f"missing={len(missing)}, unclassified={len(unclassified)}, land_flags={len(land_flags)}"
        )
        if missing:
            print(f"    Missing: {', '.join(sorted(missing))}")
        if land_flags:
            print(f"    Lands w/o Mana_producer: {', '.join(sorted(land_flags))}")

    overall_pct = 100.0 * total_hits / max(1, total_cards)
    print(
        f"Overall: {total_hits}/{total_cards} ({overall_pct:.1f}%) | "
        f"missing={len(all_missing)}, unclassified={len(all_unclassified)}, land_flags={len(all_land_flags)}"
    )
    return 0 if not all_missing and not all_land_flags else 1


def main() -> int:
    parser = argparse.ArgumentParser(
        description="Semantically audit and check pod coverage for Quadrille .sexp catalogs"
    )
    parser.add_argument("catalog", type=Path, help="Path to .sexp catalog file")
    parser.add_argument(
        "--pod",
        type=Path,
        default=None,
        help="Optional pod JSON file (e.g. data/playgroup_pod.json) to check exact coverage",
    )
    parser.add_argument(
        "--scryfall",
        type=Path,
        default=Path("data/oracle-cards.jsonl.gz"),
        help="Path to Scryfall bulk file (default: data/oracle-cards.jsonl.gz)",
    )
    parser.add_argument("--fix", action="store_true", help="Auto-repair deterministic semantic bugs in place")
    parser.add_argument(
        "--complete", action="store_true",
        help="Require exactly one compiled row with matching metadata for every Commander-legal source card",
    )
    parser.add_argument(
        "--reviewed-extremes", type=Path,
        help="Accept only reviewed large values with an exact Oracle ID, text hash and ability match in this CSV",
    )
    args = parser.parse_args()
    rc = 0
    if args.pod is not None:
        rc = max(rc, audit_pod(args.catalog, args.pod))
        if not args.scryfall.exists() and not args.complete:
            if args.fix:
                print(
                    f"Warning: --fix skipped because Scryfall bulk file was not found at {args.scryfall}",
                    file=sys.stderr,
                )
            return rc
    if not args.scryfall.exists():
        parser.error(f"Scryfall bulk file not found: {args.scryfall}")
    return max(rc, audit(
        args.catalog, args.scryfall, fix=args.fix, complete=args.complete, reviews=args.reviewed_extremes
    ))


if __name__ == "__main__":
    raise SystemExit(main())

#!/usr/bin/env python3
"""Semantic & pod-coverage auditor for Quadrille .sexp card catalogs.

Cross-checks every card in a compiled .sexp catalog against Scryfall's ground-truth
oracle text to catch semantic tagging bugs (e.g., fetchlands tagged as Ramp without
Mana_producer, non-basic ramp marked basic_only, hallucinated mana producers,
missed tap-for-mana lands, missed counterspells, shock/bond lands marked tapped),
and/or audits catalog coverage across all seats in a Quadrille pod JSON file.

Usage:
  python3 tools/audit_catalog.py catalogs/edh_staples.sexp --pod data/playgroup_pod.json
  python3 tools/audit_catalog.py catalogs/edh_staples.sexp --scryfall data/oracle-cards.jsonl.gz
  python3 tools/audit_catalog.py catalogs/edh_staples.sexp --scryfall data/oracle-cards.jsonl.gz --fix
"""

from __future__ import annotations

import argparse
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


def audit(sexp_path: Path, scryfall_path: Path, *, fix: bool) -> int:
    raw_cards = cc.load_scryfall_bulk(scryfall_path)
    oracle_by_name: dict[str, dict[str, Any]] = {}
    for c in raw_cards:
        if c.get("legalities", {}).get("commander") == "legal":
            fn = c["name"].split("//")[0].strip().lower()
            if fn not in oracle_by_name:
                oracle_by_name[fn] = cc.normalize_scryfall_card(c)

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
        "hallucinated_mana": [],
        "missed_tap_add_mana_land": [],
        "shock_or_bond_marked_tapped": [],
        "nonbasic_ramp_marked_basic_only": [],
        "land_with_ramp_no_mana": [],
        "missed_counterspell": [],
        "extreme_values": [],
    }
    fixed_lines: list[str] = []
    fixes_applied = 0

    for line in lines:
        if not line.strip():
            continue
        name = parse_sexp_name(line)
        if not name:
            fixed_lines.append(line)
            continue
        c = oracle_by_name.get(name.lower(), {})
        oracle = c.get("oracle_text") or ""
        olow = oracle.lower()
        tline = c.get("type_line", "")
        is_land = "Land" in tline.split("//")[0]

        cur_line = line
        # Auto-fix deterministic invariants if requested
        if fix and is_land and "(Ramp " in cur_line and "(Mana_producer " not in cur_line:
            base_abs, _ = cc.deterministic_abilities(c)
            if not base_abs:
                base_abs = [{"kind": "mana_producer", "produces": "Any", "amount": 1}]
                if "onto the battlefield tapped" in olow and "unless" not in olow:
                    base_abs.append({"kind": "enters_tapped"})
            cur_line = cc.card_to_sexp(c, base_abs)
            fixes_applied += 1
        elif fix and "(Ramp " in cur_line and "(basic_only true)" in cur_line and "basic" not in olow:
            cur_line = cur_line.replace("(basic_only true)", "(basic_only false)")
            fixes_applied += 1

        fixed_lines.append(cur_line)

        stats["total"] += 1
        has_mana = "(Mana_producer " in cur_line
        has_ramp = "(Ramp " in cur_line
        has_draw = "(Card_draw " in cur_line
        has_tutor = "(Tutor " in cur_line
        has_inter = "(Interaction " in cur_line
        has_tapped = "Enters_tapped" in cur_line
        if any(
            [
                has_mana,
                has_ramp,
                has_draw,
                has_tutor,
                has_inter,
                has_tapped,
                "Haste" in cur_line,
                "Extra_land_drop" in cur_line,
                "Landfall_draw" in cur_line,
            ]
        ):
            stats["with_abilities"] += 1
        stats["mana"] += int(has_mana)
        stats["ramp"] += int(has_ramp)
        stats["draw"] += int(has_draw)
        stats["tutor"] += int(has_tutor)
        stats["interaction"] += int(has_inter)
        stats["tapped"] += int(has_tapped)

        snippet = oracle[:85].replace("\n", " ")
        if (
            has_mana
            and not c.get("produced_mana")
            and not any(
                k in olow
                for k in ["add {", "add one mana", "add two mana", "add three mana", "add mana", "treasure", "search your library"]
            )
        ):
            flags["hallucinated_mana"].append((name, snippet))
        if is_land and "{t}: add" in olow and not has_mana:
            flags["missed_tap_add_mana_land"].append((name, snippet))
        if has_tapped and ("pay 2 life" in olow or "two or more opponents" in olow):
            flags["shock_or_bond_marked_tapped"].append((name, snippet))
        if has_ramp and "(basic_only true)" in cur_line and "basic" not in olow and "search your library" in olow:
            flags["nonbasic_ramp_marked_basic_only"].append((name, snippet))
        if is_land and has_ramp and not has_mana:
            flags["land_with_ramp_no_mana"].append((name, snippet))
        if "counter target" in olow and not has_inter:
            flags["missed_counterspell"].append((name, snippet))
        for dm in re.findall(r"\(Card_draw (\d+)\)", cur_line):
            if int(dm) > 7:
                flags["extreme_values"].append((name, f"Card_draw={dm}"))
        for mm in re.findall(r"\(amount (\d+)\)", cur_line):
            if int(mm) > 5:
                flags["extreme_values"].append((name, f"Mana_producer amount={mm}"))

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
                if "(card_types (Land))" in line and "(Mana_producer " not in line:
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
    args = parser.parse_args()
    rc = 0
    if args.pod is not None:
        rc = max(rc, audit_pod(args.catalog, args.pod))
        if not args.scryfall.exists():
            if args.fix:
                print(
                    f"Warning: --fix skipped because Scryfall bulk file was not found at {args.scryfall}",
                    file=sys.stderr,
                )
            return rc
    return max(rc, audit(args.catalog, args.scryfall, fix=args.fix))


if __name__ == "__main__":
    raise SystemExit(main())

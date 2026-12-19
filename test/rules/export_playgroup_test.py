"""Exercise the section-based input consumed by export_playgroup_pod.py."""

import runpy
import sys
import tempfile
from pathlib import Path


def check(parse_decklist):
    with tempfile.TemporaryDirectory() as directory:
        path = Path(directory) / "decklist.txt"

        def parse(section, board="98 Plains"):
            path.write_text(f"// Commander (1)\n{section}\n// Lands\n{board}\n", encoding="utf-8")
            return parse_decklist(path)

        commander = "1 Tymna the Weaver"
        partner = "1 Ravos, Soultender"
        assert parse(commander, f"{partner}\n98 Plains") == (
            ["Tymna the Weaver"], [(1, "Ravos, Soultender"), (98, "Plains")]
        )
        leaders = ["Tymna the Weaver", "Ravos, Soultender"]
        assert parse(f"{commander}\n{partner}") == (leaders, [(98, "Plains")])
        assert parse(f"{commander}\n// Commanders (2)\n{partner}")[0] == leaders
        path.write_text(f"Commander:\n{commander}\n{partner}\nDeck:\n98 Plains\n", encoding="utf-8")
        assert parse_decklist(path) == (leaders, [(98, "Plains")])
        for section in [
            f"{commander}\n{partner}\n1 Karlov of the Ghost Council",
            f"{commander}\n{commander}",
            "2 Tymna the Weaver",
            "0 Tymna the Weaver",
            f"{commander}\nRavos, Soultender",
            "",
        ]:
            try:
                parse(section)
            except ValueError as error:
                assert "commander" in str(error).lower()
            else:
                raise AssertionError(f"Accepted an unsupported commander section {section!r}")


def check_adventure(to_oracle_card):
    for front_type, cost in [("Creature", "{1}{G}"), ("Land", "")]:
        card = to_oracle_card({
            "name": "Destination // Journey",
            "layout": "adventure",
            "type_line": f"{front_type} // Sorcery — Adventure",
            "mana_cost": cost + " // {U}",
            "color_identity": ["U", "G"],
            "card_faces": [
                {"name": "Destination", "type_line": front_type, "mana_cost": cost},
                {"name": "Journey", "type_line": "Sorcery — Adventure", "mana_cost": "{U}"},
            ],
        })
        assert card["name"] == "Destination"
        assert card["types"] == [front_type]
        assert card["mana_cost"] == {"generic": int(bool(cost)), "colored": ["G"] if cost else []}
        assert card["color_identity"] == ["U", "G"]


if __name__ == "__main__":
    exporter = runpy.run_path(sys.argv[1])
    check(exporter["parse_decklist"])
    check_adventure(exporter["to_oracle_card"])

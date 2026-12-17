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
            "Tymna the Weaver", [(1, "Ravos, Soultender"), (98, "Plains")]
        )
        for section in [
            f"{commander}\n{partner}",
            f"{commander}\n// Commanders (2)\n{partner}",
            f"{commander}\n1 Karlov of the Ghost Council",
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


if __name__ == "__main__":
    check(runpy.run_path(sys.argv[1])["parse_decklist"])

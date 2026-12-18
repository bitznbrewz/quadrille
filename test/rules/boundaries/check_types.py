"""Compile against the public interfaces, without linking or executing a game."""

from pathlib import Path
import subprocess
import sys
import tempfile


compiler, interfaces = sys.argv[1:]
preamble = """open Quadrille_rules
open Cr_types
open Cr_card_dsl.Effect
"""


def check(path, source, expected=None):
    path.write_text(preamble + source + "\n")
    result = subprocess.run(
        [compiler, "-stop-after", "typing", "-I", interfaces, str(path)],
        capture_output=True, text=True, check=False,
    )
    if expected is None:
        if result.returncode != 0:
            raise AssertionError(f"{source}\n{result.stderr}")
    elif result.returncode == 0 or expected not in result.stderr:
        raise AssertionError(f"{source}\nExpected type error for {expected}\n{result.stderr}")


with tempfile.TemporaryDirectory() as tmp:
    path = Path(tmp) / "Probe.ml"
    check(path, """
let _ = Deal_damage_to_target (`Creature (Controlled_by Opponent), 1)
let _ = Target_player_draws (`Player You, 1)
let _ = Return_gy_card_to_hand (`Own_gy_card Any)
let _ = Reanimate_gy_card {target = `Gy_permanent Any; tapped = false; lose_mv_life = false}
let _ = Cr_card_dsl.Spell.Permanent_aura {enchant = `Permanent Any}
let read_object (o : Cr_object.t) : Printed_characteristics.t = o.printed
let read_evaluated (e : Evaluated_characteristics.t) = e.types, e.subtypes, e.power, e.keywords
""")
    for expression, domain in [
        ("Deal_damage_to_target (`No_target, 2)", "damageable"),
        ("Deal_damage_to_target (`Spell Object_filter.Any, 2)", "damageable"),
        ("Deal_damage_to_target (`Permanent Object_filter.Any, 2)", "damageable"),
        ("Target_player_draws (`Permanent Object_filter.Any, 1)", "player"),
        ("Target_player_draws (`Damageable (Player_rel.Any, Object_filter.Any), 1)", "player"),
        ("Return_gy_card_to_hand (`Gy_card Object_filter.Any)", "own_gy_card"),
        ("Reanimate_gy_card {target = `Gy_card Object_filter.Any; tapped = false; lose_mv_life = false}", "gy_permanent"),
        ("Cr_card_dsl.Spell.Permanent_aura {enchant = `Player Player_rel.Any}", "permanent"),
    ]:
        check(path, "let _ = " + expression, "Target_spec." + domain)
    check(path, "let read_object (o : Cr_object.t) = o.oracle.types", "no field oracle")
    check(path, "let read_object (o : Cr_object.t) : Evaluated_characteristics.t = o.printed",
          "Printed_characteristics.t")
    for field in ["types", "subtypes", "power", "toughness", "keywords", "oracle"]:
        check(path, f"let read_object (o : Cr_object.t) = o.printed.{field}", f"Unbound record field {field}")

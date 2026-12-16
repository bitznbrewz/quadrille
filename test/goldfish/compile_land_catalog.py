"""Compile offline fixtures for OCaml's catalog reader and solitaire tests."""

from pathlib import Path
import sys

sys.path.insert(0, str(Path(sys.argv[1]).resolve().parent))
from compile_catalog import card_to_sexp, deterministic_abilities, sanitize_abilities


def compile_land(name, mana, text):
    card = {
        "name": name,
        "type_line": "Land",
        "produced_mana": list(mana),
        "oracle_text": text,
    }
    abilities, requires_model = deterministic_abilities(card)
    assert not requires_model, name
    return card_to_sexp(card, sanitize_abilities(card, abilities))


print(compile_land("Ancient Tomb", "C", "{T}: Add {C}{C}. This land deals 2 damage to you."))
print(compile_land(
    "Darkslick Shores", "BU",
    "This land enters tapped unless you control two or fewer other lands.\n{T}: Add {U} or {B}.",
))
print(compile_land(
    "Frostboil Snarl", "UR",
    "As this land enters, you may reveal an Island or Mountain card from your hand. "
    "If you don't, this land enters tapped.\n{T}: Add {U} or {R}.",
))
print(compile_land(
    "Izzet Boilerworks", "RU",
    "This land enters tapped. When this land enters, return a land you control "
    "to its owner's hand. {T}: Add {U}{R}.",
))

# A fixed output, a choice, and a cost have different mana semantics.
assert "(amount 2)" not in compile_land("Choice", "UR", "{T}: Add {U} or {R}.")
assert "(amount 2)" not in compile_land("Cost", "C", "{C}{C}, {T}: Add {C}.")
assert "(amount 2)" not in compile_land("Bonus", "C", "{T}: Add {C}. If you control a creature, add {C}{C} instead.")

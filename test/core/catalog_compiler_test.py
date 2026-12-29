"""Offline regression tests for Scryfall compilation and semantic auditing."""

import contextlib
import hashlib
import http.client
import http.server
import io
import json
import os
import select
import socketserver
import sys
import tempfile
import threading
import unittest
from pathlib import Path
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "tools"))
import audit_catalog
import compile_catalog as compiler


class CatalogCompilerTest(unittest.TestCase):
    def test_only_simple_lands_skip_classification(self):
        for text in (
            "{T}: Add {C}.\n{T}, Sacrifice this land: Destroy target land.",
            "{T}: Add {C}.\n{3}, {T}, Sacrifice a land: Destroy target nonbasic land.",
            "Indestructible\n{T}: Add {C}.",
            "Hexproof\nThis land enters tapped.\nWhen this land enters, sacrifice two lands.\n"
            "{T}: Add three mana of any one color.",
            "{T}, Sacrifice this land: Search your library for a basic land card, "
            "put it onto the battlefield tapped, then shuffle.\n{4}, {T}: Draw a card.",
        ):
            with self.subTest(text=text):
                card = dict(type_line="Land", produced_mana=["C"], oracle_text=text)
                base, needs_model = compiler.deterministic_abilities(card)
                self.assertTrue(needs_model)
                if "three mana" in text:
                    self.assertFalse(any(ab["kind"] == "mana_producer" for ab in base))
        for text in ("{T}: Add {C}.", "This land enters tapped.\n{T}: Add {U} or {B}."):
            with self.subTest(text=text):
                base, needs_model = compiler.deterministic_abilities(dict(type_line="Land", oracle_text=text))
                self.assertFalse(needs_model)
                self.assertEqual(base[-1]["amount"], 1)

    def test_conditional_land_estimate_uses_an_opening_board(self):
        tapped = {"kind": "enters_tapped"}
        for condition, expected in (
            ("you control a Plains or an Island", True),
            ("you control two or more other lands", True),
            ("you control two or more basic lands", True),
            ("you control two or fewer other lands", False),
            ("you have two or more opponents", False),
            ("it's your first, second, or third turn of the game", False),
        ):
            with self.subTest(condition=condition):
                card = dict(type_line="Land", oracle_text=f"This land enters tapped unless {condition}.\n"
                            "{T}: Add {W} or {U}.", produced_mana=["U", "W"])
                base, needs_model = compiler.deterministic_abilities(card)
                self.assertFalse(needs_model)
                self.assertEqual(tapped in base, expected)
                for guess in ([], [tapped]):
                    self.assertEqual(tapped in compiler.sanitize_abilities(card, guess), expected)

    def test_audit_distinguishes_conditional_and_unconditional_entry(self):
        card = dict(name="Darkslick Shores", type_line="Land", legalities={"commander": "legal"},
                    oracle_text="This land enters tapped unless you control two or fewer other lands.\n"
                                "{T}: Add {U} or {B}.")
        base, needs_model = compiler.deterministic_abilities(card)
        self.assertFalse(needs_model)
        self.assertEqual(base[0], {"kind": "enters_tapped_after", "count": 2})
        with tempfile.TemporaryDirectory() as tmp, contextlib.redirect_stdout(io.StringIO()):
            source, catalog = Path(tmp) / "cards.json", Path(tmp) / "cards.sexp"
            source.write_text(json.dumps([card]))
            for abilities, status in ((base, 0), (base[1:], 1), (base + [{"kind": "enters_tapped"}], 1)):
                catalog.write_text(compiler.card_to_sexp(card, abilities))
                self.assertEqual(audit_catalog.audit(catalog, source, fix=False, complete=True), status)

    def test_separate_card_faces(self):
        mana = {"kind": "mana_producer", "amount": 1, "produces": "U"}
        for text, expected in (("Return target spell to its owner's hand.", []), ("{T}: Add {U}.", [mana])):
            card = compiler.normalize_scryfall_card(dict(
                layout="modal_dfc", produced_mana=["U"], type_line="Instant // Land",
                card_faces=[{"oracle_text": text}, {"oracle_text": "{T}: Add {U}."}],
            ))
            self.assertEqual(compiler.sanitize_abilities(card, [mana]), expected)
        haste = {"kind": "haste"}
        for text, expected in (("Flying", []), ("Flying, haste", [haste])):
            card = compiler.normalize_scryfall_card(dict(
                layout="transform", keywords=["Flying", "Haste"], type_line="Creature // Creature",
                card_faces=[{"oracle_text": text}, {"oracle_text": "Haste"}],
            ))
            self.assertEqual(compiler.deterministic_abilities(card)[0], expected)
            self.assertEqual(compiler.sanitize_abilities(card, [haste]), expected)
        card["card_faces"][0]["oracle_text"] = "Gain control of target creature. It gains haste."
        self.assertEqual(compiler.deterministic_abilities(card)[0], [])

    def test_cost_uses_explicit_empty_front_and_rejects_invalid_slash_pips(self):
        card = compiler.normalize_scryfall_card(dict(
            layout="adventure", mana_cost="{2}{B}", card_faces=[{"mana_cost": ""}, {"mana_cost": "{2}{B}"}],
        ))
        self.assertEqual(card["mana_cost"], "")
        self.assertEqual(compiler.mana_cost_to_sexp("{2/G}{C/W}{R/P}{B/U}{G/U/P}")[1], 6)
        for pip in ("{1/2}", "{2/C}", "{C/P}", "{W/W}", "{U/U/P}", "{2/U/P}"):
            with self.subTest(pip=pip), self.assertRaises(ValueError):
                compiler.mana_cost_to_sexp(pip)

    def test_disabling_auras_do_not_make_mana_for_the_caster(self):
        mana = {"kind": "mana_producer", "produces": "Any", "amount": 1}
        for text in (
            'Enchanted permanent is a colorless land with "{T}: Add {C}" and loses all other card types and abilities.',
            'Enchanted permanent is a Treasure artifact with "{T}, Sacrifice this artifact: Add one mana of any color," '
            'and it loses all other abilities.',
        ):
            card = dict(type_line="Enchantment — Aura", produced_mana=["C"], oracle_text=text)
            self.assertEqual(compiler.sanitize_abilities(card, [mana]), [])

    def test_no_fallback_row_on_model_failure_and_resume_retries(self):
        with tempfile.TemporaryDirectory() as tmp, contextlib.redirect_stderr(io.StringIO()):
            bulk, dest = Path(tmp) / "bulk.json", Path(tmp) / "catalog.sexp"
            cards = [dict(name=name, type_line="Instant", oracle_text="Draw a card.",
                          legalities={"commander": "legal"}) for name in ("First", "Retry")]
            bulk.write_text(json.dumps(cards))
            args = ["compile_catalog", "--scryfall-bulk", str(bulk), "--out", str(dest), "--concurrency", "1"]
            reply = ([{"kind": "card_draw", "amount": 1}], 4)
            with mock.patch.object(compiler, "classify_with_llm", side_effect=[reply, TimeoutError("offline"), reply]) as call:
                with mock.patch.object(sys, "argv", args):
                    self.assertNotEqual(compiler.main(), 0)
                self.assertEqual(compiler.existing_names_in_sexp(dest), {"first"})
                with mock.patch.object(sys, "argv", args + ["--resume"]):
                    self.assertEqual(compiler.main(), 0)
                self.assertEqual([c.args[0]["name"] for c in call.call_args_list], ["First", "Retry", "Retry"])
                self.assertEqual(len(dest.read_text().splitlines()), 2)

    def test_damage_to_the_same_creature(self):
        for text, expected in (
            ("Target creature deals damage to itself equal to its power.", "removal"),
            ("Target creature deals damage equal to its power to itself.", "removal"),
            ("Sacrifice two Foods: Target creature deals 6 damage to itself.", "removal"),
            ("Each creature deals damage to itself equal to its power.", "board_wipe"),
            ("III — Each tapped creature deals damage to itself equal to its power.", "board_wipe"),
        ):
            with self.subTest(text=text):
                card = {"oracle_text": text}
                tag = {"kind": "interaction", "interaction_kind": expected}
                self.assertEqual(compiler.sanitize_abilities(card, []), [tag])
                self.assertEqual(compiler.sanitize_abilities(card, [tag]), [tag])
        for text in (
            "{T}: This creature deals 1 damage to itself.",
            "Target creature you control deals damage to itself equal to its power.",
            "Each creature deals damage equal to its power to its controller.",
        ):
            self.assertFalse(compiler.required_interactions({"oracle_text": text}))
        card = {
            "oracle_text": "Gain 2 life.\n//\nTarget creature deals 6 damage to itself.",
            "layout": "modal_dfc",
        }
        self.assertFalse(compiler.required_interactions(card))

    def test_combat_triggers_and_sacrifice_recipients(self):
        removal = {"kind": "interaction", "interaction_kind": "removal"}
        for text in (
            "Flanking",
            "All Sliver creatures have flanking.",
            "Flying\nAnnihilator 2",
            "It has annihilator X, where X is its power.",
        ):
            with self.subTest(text=text):
                self.assertEqual(compiler.sanitize_abilities({"oracle_text": text}, []), [removal])
        self.assertFalse(compiler.required_interactions({"oracle_text": "Target creature loses flanking."}))
        for trigger in (
            "Whenever an opponent sacrifices an artifact, this creature deals 2 damage to them.",
            "Whenever an opponent sacrifices a noncreature token, that player gets two poison counters.",
        ):
            with self.subTest(trigger=trigger):
                self.assertEqual(compiler.sanitize_abilities({"oracle_text": trigger}, [removal]), [])
                card = {"oracle_text": "Each opponent sacrifices a creature of their choice.\n" + trigger}
                self.assertEqual(compiler.sanitize_abilities(card, [removal]), [removal])

    def test_mass_toughness_loss_without_keywords(self):
        wipe = {"kind": "interaction", "interaction_kind": "board_wipe"}
        draw = {"kind": "card_draw", "amount": 1}
        for text in (
            "When this creature enters, creatures your opponents control get -2/-2 until end of turn.",
            "Other creatures you control get +2/+2.\nCreatures your opponents control get -2/-2.",
            "Non-Elf creatures get -3/-3 until end of turn.",
            "White creatures get +1/-1.",
            "Creature tokens get -1/-1.",
            "Draw a card. Creatures target player controls get -X/-X until end of turn.",
        ):
            with self.subTest(text=text):
                card = {"oracle_text": text}
                self.assertEqual(compiler.sanitize_abilities(card, []), [wipe])
                self.assertEqual(compiler.sanitize_abilities(card, [draw, wipe]), [draw, wipe])
        for text in (
            "Creatures your opponents control get -4/-0 until end of turn.",
            "Creatures you control get -1/-1.",
            "This creature gets -1/-1 for each card in your hand.",
            "Up to two target creatures your opponents control get -1/-1 until end of turn.",
        ):
            with self.subTest(text=text):
                self.assertFalse(compiler.required_interactions({"oracle_text": text}))
        card = {"oracle_text": "Draw a card.\n//\nCreatures get -1/-1.", "layout": "modal_dfc"}
        self.assertFalse(compiler.required_interactions(card))

    def test_removing_loyalty_can_remove_planeswalkers(self):
        for text, kind in (
            ("Sacrifice this creature: Remove all counters from target permanent.", "removal"),
            ("As this creature enters, remove all counters from all permanents.", "board_wipe"),
        ):
            expected = {"kind": "interaction", "interaction_kind": kind}
            self.assertEqual(compiler.sanitize_abilities({"oracle_text": text}, []), [expected])
        for text in (
            "Remove all counters from target nonland permanent you control.",
            "Remove all time counters from all permanents.",
            "Remove all counters from target creature.",
        ):
            self.assertFalse(compiler.required_interactions({"oracle_text": text}))

    def test_exiling_a_source_is_a_cost(self):
        removal = {"kind": "interaction", "interaction_kind": "removal"}
        protect = {"kind": "interaction", "interaction_kind": "protection"}
        cost = "{3}, {T}, Exile this land: "
        card = {"oracle_text": cost + "Target legendary creature gains hexproof and indestructible until end of turn."}
        self.assertEqual(compiler.sanitize_abilities(card, [removal, protect]), [protect])
        card = {"oracle_text": cost + "Put target creature on top of its owner's library."}
        self.assertEqual(compiler.sanitize_abilities(card, [removal]), [removal])
        card = {
            "name": "Melira, the Living Cure",
            "oracle_text": "Exile Melira: Choose another target creature or artifact. "
            "When it's put into a graveyard this turn, return that card to the battlefield under its owner's control.",
        }
        self.assertEqual(compiler.sanitize_abilities(card, [removal, protect]), [protect])

    def test_forced_sacrifice_and_blight(self):
        for text, role in (
            ("Pay 1 life, Blight 2: Target opponent blights 2.", "Removal"),
            ("Each opponent blights 1.", "Removal"),
            ("Each player whose coin comes up tails sacrifices a creature of their choice.", "Removal"),
            ("If you win the flip, each blocking creature is sacrificed by its controller.", "Board_wipe"),
            ("Each player exiles all artifact cards from their graveyard, "
             "then sacrifices all artifacts they control.", "Board_wipe"),
        ):
            with self.subTest(text=text):
                self.assertIn(role, compiler.required_interactions({"oracle_text": text}))
        for text in (
            "You may blight 2. If you do, draw a card.",
            "Whenever an opponent blights 1, draw a card.",
            "Each player may sacrifice a creature of their choice.",
            "Whenever this creature is dealt damage, sacrifice that many permanents.",
        ):
            self.assertFalse(compiler.required_interactions({"oracle_text": text}))

    def test_counting_keywords_does_not_grant_them(self):
        haste = {"kind": "haste"}
        shield = {"kind": "interaction", "interaction_kind": "protection"}
        clause = "X is the number of abilities from among haste and hexproof found among creatures you control."
        for prefix, expected in (
            ("", []),
            ("Haste\n", [haste]),
            ("Ward {2}\n", [shield]),
            ("Haste, hexproof\n", [haste, shield]),
        ):
            with self.subTest(prefix=prefix):
                card = {"oracle_text": prefix + clause}
                self.assertEqual(compiler.sanitize_abilities(card, [haste, shield]), expected)

    def test_nonbasic_is_not_basic_only(self):
        ramp = {"kind": "ramp", "lands_fetched": 1, "basic_only": True}
        for word in ("basic", "nonbasic", "Forest"):
            with self.subTest(word=word):
                card = {"oracle_text": f"Search your library for a {word} land card."}
                [actual] = compiler.sanitize_abilities(card, [ramp])
                self.assertEqual(actual["basic_only"], word == "basic")

    def test_creatures_that_supply_a_new_forest(self):
        green = {"kind": "mana_producer", "produces": "G", "amount": 1}
        for text in (
            "Nontoken creatures you control are Forest lands in addition to their other types.",
            "Whenever another nontoken creature you control dies, you may return it to the "
            "battlefield face down under its owner's control. It's a Forest land.",
        ):
            card = {"type_line": "Legendary Creature — Treefolk", "oracle_text": text}
            self.assertTrue(compiler.has_mana_evidence(card))
            self.assertEqual(compiler.sanitize_abilities(card, []), [green])
            self.assertEqual(compiler.sanitize_abilities(card, [green]), [green])
        card = {"type_line": "Creature", "oracle_text": "Target land becomes a Forest until end of turn."}
        self.assertFalse(compiler.has_mana_evidence(card))
        self.assertEqual(compiler.sanitize_abilities(card, [green]), [])
        copy = {
            "type_line": "Enchantment",
            "oracle_text": "You may have this enchantment enter as a copy of any land on the battlefield.",
        }
        self.assertTrue(compiler.has_mana_evidence(copy))

    def test_forest_tokens_supply_green_mana(self):
        green = {"kind": "mana_producer", "produces": "G", "amount": 1}
        for text in (
            "Create X 1/1 green Forest Dryad land creature tokens.",
            "Whenever equipped creature attacks, create a 1/1 green Forest Dryad land creature token.",
        ):
            card = {"oracle_text": text}
            self.assertTrue(compiler.has_mana_evidence(card))
            self.assertEqual(compiler.sanitize_abilities(card, []), [green])
        text = "Target opponent creates a 1/1 green Forest Dryad land creature token."
        self.assertIsNone(compiler.implicit_mana({"oracle_text": text}))

    def test_land_grants_count_only_the_extra_mana(self):
        guess = {"kind": "mana_producer", "produces": "Any", "amount": 2}
        for text, amount, color in (
            ('Enchanted land has "{T}: Add one mana of any color."', 0, "Any"),
            ('Enchanted land has "{T}: Add two mana of any one color."', 1, "Any"),
            ('Lands you control have "{T}: Add three mana of any one color."', 2, "Any"),
            ('Basic lands you control have "{T}: Add {C}{C}. Spend this mana only on costs that contain {X}."', 1, "C"),
        ):
            with self.subTest(text=text):
                expected = [dict(guess, amount=amount, produces=color)] if amount else []
                self.assertEqual(compiler.sanitize_abilities({"oracle_text": text}, [guess]), expected)
        for text in (
            'Creatures you control have "{T}: Add one mana of any color."',
            'Lands you control have "{T}: Add one mana of any color."\n{T}: Add one mana of any color.',
            'Whenever you tap enchanted land for mana, add an additional {G}.',
        ):
            self.assertIsNone(compiler.fixed_tap_mana({"oracle_text": text}))

    def test_indirect_mana_uses_one_tap_and_only_the_increment(self):
        for text, amount in (
            ("If you tap a permanent for mana, it produces twice as much of that mana instead.", 1),
            ("If you tap a basic land for mana, it produces three times as much of that mana instead.", 2),
            ("This artifact has all activated abilities of all lands on the battlefield.", 1),
            ("It has all activated abilities of all land cards in all graveyards.", 1),
        ):
            with self.subTest(text=text):
                card = {"oracle_text": text}
                expected = {"kind": "mana_producer", "produces": "Any", "amount": amount}
                self.assertTrue(compiler.has_mana_evidence(card))
                self.assertEqual(compiler.sanitize_abilities(card, [dict(expected, amount=3)]), [expected])
        for text in (
            "If you tap a land for mana, it produces {B} instead of any other type and amount.",
            "If an opponent taps a permanent for mana, it produces twice as much of that mana instead.",
            "This creature has all activated abilities of lands your opponents control except mana abilities.",
            "Activated abilities of lands you control cost {1} less to activate.",
        ):
            self.assertIsNone(compiler.implicit_mana({"oracle_text": text}))

    def test_nonmana_counters(self):
        mana = {"kind": "mana_producer", "produces": "Any", "amount": 2}
        tutor = {"kind": "tutor", "target": "artifact", "to_hand": True}
        for text in (
            "Search your library for an Equipment card. You get {E}{E}.",
            "You get {TK}{TK}, then you may put a sticker on a nonland permanent you own.",
            "You may put a treasure counter on this enchantment.",
        ):
            with self.subTest(text=text):
                card = {"oracle_text": text}
                self.assertFalse(compiler.has_mana_evidence(card))
                self.assertEqual(compiler.sanitize_abilities(card, [mana, tutor]), [tutor])

    def test_real_mana_alongside_counters(self):
        mana = {"kind": "mana_producer", "produces": "Any", "amount": 1}
        for text in (
            "{T}, Pay {E}: Add one mana of any color.",
            "{T}: Add one mana of any color.\n{3}, {T}: You get {TK}.",
            "You may get {TK} or create a Treasure token.",
        ):
            with self.subTest(text=text):
                card = {"oracle_text": text}
                self.assertTrue(compiler.has_mana_evidence(card))
                self.assertEqual(compiler.sanitize_abilities(card, [mana]), [mana])

    def test_fixed_tap_output_includes_every_symbol_once(self):
        incorrect = {"kind": "mana_producer", "produces": "B", "amount": 1}
        tapped = {"kind": "enters_tapped"}
        for card_type, text, symbols in (
            ("Artifact", "{T}: Add {C}{C}{C}.", {"C": 3}),
            ("Land", "This land enters tapped.\n{T}: Add {G}{U}.", {"G": 1, "U": 1}),
            ("Creature", "{T}: Add {C}{U}. Spend this mana only on abilities.", {"C": 1, "U": 1}),
        ):
            with self.subTest(text=text):
                card = {"type_line": card_type, "oracle_text": text}
                expected = [
                    {"kind": "mana_producer", "produces": color, "amount": amount}
                    for color, amount in symbols.items()
                ]
                self.assertEqual(compiler.fixed_tap_mana(card), expected)
                result = compiler.sanitize_abilities(card, [tapped, incorrect, incorrect])
                self.assertEqual(result, [tapped, *expected])

    def test_distinguish_tap_output_from_costs_grants_and_optional_modes(self):
        for text in (
            "{T}: Add {C}{C}. Activate only if you control five or more lands.",
            "{T}: Add {C}. Activate only if there are two or more oil counters on this artifact.",
            "{1}, {T}: Add {G}{U}.",
            '{T}: Add {C}.\n{T}: Add one mana of any color.',
            'Other creatures you control have "{T}: Add {G}."',
            "{T}: Add {C}. If you have the initiative, add {C}{C} instead.",
        ):
            with self.subTest(text=text):
                self.assertIsNone(compiler.fixed_tap_mana({"oracle_text": text}))

    def test_signet_and_talisman_produce_one_net_mana(self):
        single = {"kind": "mana_producer", "produces": "U/R", "amount": 1}
        double = dict(single, amount=2)
        alternatives = [single, dict(single, produces="C")]
        for text in (
            "{1}, {T}: Add {U}{R}.",
            "{T}: Add {C}.\n{T}: Add {U} or {R}. This artifact deals 1 damage to you.",
        ):
            with self.subTest(text=text):
                card = {"type_line": "Artifact", "oracle_text": text}
                self.assertEqual(compiler.deterministic_abilities(card), ([single], False))
                self.assertEqual(compiler.sanitize_abilities(card, alternatives), [single])
                self.assertEqual(compiler.sanitize_abilities(card, [double]), [single])
                self.assertIsNone(compiler.net_tap_choice(dict(card, oracle_text=text + "\n{T}: Draw a card.")))

    def test_color_filter_contributes_no_extra_mana(self):
        colorless = {"kind": "mana_producer", "produces": "C", "amount": 1}
        flexible = dict(colorless, produces="Any")
        for mode in (
            "{1}, {T}: Add one mana of any color.",
            "{1}, {T}: Add {U}, {B}, or {R}.",
            "{1}, {T}: Add {B}.\n{2}, {T}: Add {U} or {R}.",
            "{5}, {T}: Add {W}{U}{B}{R}{G}.",
            "{5}, {T}: Add five mana in any combination of colors.",
        ):
            with self.subTest(mode=mode):
                card = {"type_line": "Land", "oracle_text": "{T}: Add {C}.\n" + mode}
                self.assertEqual(compiler.deterministic_abilities(card), ([colorless], False))
                self.assertEqual(compiler.sanitize_abilities(card, [flexible]), [colorless])
        for mode in (
            "{1}, {T}: Add {G}{U}.",
            "{3}, {T}: Add {B} for each basic Swamp you control.",
            "{T}: Add one mana of any color.",
            "{4}, {T}: Add {W}{U}{B}{R}{G}.",
        ):
            self.assertIsNone(compiler.fixed_tap_mana({"oracle_text": "{T}: Add {C}.\n" + mode}))

    def test_land_activation_cost_is_separate_from_entry(self):
        card = {
            "name": "Untaidake, the Cloud Keeper",
            "type_line": "Legendary Land",
            "produced_mana": ["C"],
            "oracle_text": (
                "Untaidake enters tapped.\n{T}, Pay 2 life: Add {C}{C}. "
                "Spend this mana only to cast legendary spells."
            ),
        }
        abilities, needs_model = compiler.deterministic_abilities(card)
        self.assertFalse(needs_model)
        self.assertEqual(
            compiler.sanitize_abilities(card, abilities),
            [
                {"kind": "enters_tapped"},
                {"kind": "mana_producer", "produces": "C", "amount": 2},
            ],
        )
        for text in (
            "As this land enters, you may pay 2 life. If you don't, it enters tapped.",
            "This land enters tapped unless you have two or more opponents.",
        ):
            card["oracle_text"] = text
            self.assertEqual(compiler.sanitize_abilities(card, [{"kind": "enters_tapped"}]), [])

    def test_fetchland_requires_land_to_battlefield(self):
        land = {"type_line": "Land"}
        for text in (
            "Search your library for a basic land card, put it into your hand.",
            "Search your library for a creature card, put it onto the battlefield.",
        ):
            land["oracle_text"] = text
            self.assertEqual(compiler.sanitize_abilities(land, []), [])
        land["oracle_text"] = "Search your library for a basic land card, put it onto the battlefield tapped."
        self.assertEqual(
            compiler.sanitize_abilities(land, []),
            [
                {"kind": "mana_producer", "produces": "Any", "amount": 1},
                {"kind": "enters_tapped"},
            ],
        )
        self.assertTrue(compiler.fetches_land(
            "Search your library for a Plains or Island card, put it onto the battlefield, then shuffle."
        ))

    def test_land_search_for_a_creature_cannot_supply_mana(self):
        land = {
            "type_line": "Legendary Land",
            "oracle_text": (
                "Colorless Eldrazi spells you cast cost {2} less to cast.\n"
                "{7}, {T}: Search your library for a colorless creature card, "
                "reveal it, put it into your hand, then shuffle."
            ),
        }
        tutor = {"kind": "tutor", "target": "creature", "to_hand": True}
        invented = {"kind": "mana_producer", "produces": "Any", "amount": 1}
        self.assertEqual(compiler.sanitize_abilities(land, [tutor, invented]), [tutor])

    def test_misread_interaction_clauses(self):
        removal = {"kind": "interaction", "interaction_kind": "removal"}
        wipe = {"kind": "interaction", "interaction_kind": "board_wipe"}
        draw = {"kind": "card_draw", "amount": 1}
        for text in (
            "Creatures target player controls get -2/-0 and lose all creature types until end of turn.",
            "Return another target historic permanent you control to its owner's hand.",
            "Return target permanent you both own and control to your hand.",
            "Destroy target artifact, creature, or land you control.",
            "Exile target player's graveyard.",
            "This creature fights another target creature you control.",
        ):
            with self.subTest(text=text):
                card = {"oracle_text": text + " Draw a card."}
                self.assertEqual(compiler.sanitize_abilities(card, [removal, wipe, draw]), [draw])
        for text in (
            "Target creature gets -2/-2 until end of turn.",
            "Target creature gets -1/-0 until end of turn. Destroy target artifact.",
            "Destroy target land you control and target land you don't control.",
            "Target creature you control fights target creature you don't control.",
            "Choose one —\n• Target creature gets -6/-0 until end of turn.\n"
            "• Switch target creature's power and toughness until end of turn.\nEntwine {B}",
            "Exile target creature or target creature card from a graveyard.",
        ):
            with self.subTest(text=text):
                card = {"oracle_text": text}
                self.assertEqual(compiler.sanitize_abilities(card, [removal]), [removal])

    def test_draw_replacements_and_evidence_costs(self):
        draw = {"kind": "card_draw", "amount": 9}
        for text in (
            "If you would draw a card, instead put the top card of the pile into your hand.",
            "You may collect evidence 9. When you do, you may cast a card from a graveyard.",
        ):
            with self.subTest(text=text):
                self.assertEqual(compiler.sanitize_abilities({"oracle_text": text}, [draw]), [])
                card = {"oracle_text": text + " Draw nine cards."}
                self.assertEqual(compiler.sanitize_abilities(card, [draw]), [draw])

    def test_audit_distinguishes_a_drawback_from_interaction(self):
        cards = [
            {"name": "Drawback", "oracle_text": "Counter target artifact spell you control."},
            {"name": "Response", "oracle_text": "Counter target spell that targets a permanent you control."},
        ]
        for card in cards:
            card.update(type_line="Instant", legalities={"commander": "legal"})
        with tempfile.TemporaryDirectory() as tmp:
            bulk = Path(tmp) / "cards.json"
            bulk.write_text(json.dumps(cards))
            catalog = Path(tmp) / "cards.sexp"
            catalog.write_text("".join(compiler.card_to_sexp(card, []) + "\n" for card in cards))
            with contextlib.redirect_stdout(io.StringIO()) as captured:
                self.assertEqual(audit_catalog.audit(catalog, bulk, fix=False), 1)
            self.assertIn("Response", captured.getvalue())
            self.assertNotIn("Drawback", captured.getvalue())

    def test_audit_reads_bare_haste_and_multitype_lands(self):
        odric = dict(name="Odric, Blood-Cursed", type_line="Legendary Creature",
                     oracle_text="X is the number of abilities from among haste and hexproof found among creatures.",
                     legalities={"commander": "legal"})
        with tempfile.TemporaryDirectory() as tmp, contextlib.redirect_stdout(io.StringIO()) as captured:
            source, catalog = Path(tmp) / "cards.json", Path(tmp) / "cards.sexp"
            source.write_text(json.dumps([odric]))
            catalog.write_text(compiler.card_to_sexp(odric, [{"kind": "haste"}, {"kind": "card_draw", "amount": 1}]))
            self.assertEqual(audit_catalog.audit(catalog, source, fix=False, complete=True), 1)
            self.assertIn("contradicted_role", captured.getvalue())
            land = dict(name="Darksteel Citadel", type_line="Artifact Land")
            source.write_text(json.dumps([["Seat_0", dict(name="Test", commander=odric, mainboard=[land])]]))
            catalog.write_text(compiler.card_to_sexp(odric, []) + "\n" + compiler.card_to_sexp(land, []))
            self.assertEqual(audit_catalog.audit_pod(catalog, source), 1)
            self.assertIn("land_flags=1", captured.getvalue())

    def test_high_value_review_is_scoped_to_id_text_and_tag(self):
        card = dict(
            name="Outlier", type_line="Sorcery", oracle_id="id1", oracle_text="Draw eight cards.",
            legalities={"commander": "legal"},
        )
        draw = {"kind": "card_draw", "amount": 8}
        with tempfile.TemporaryDirectory() as tmp, contextlib.redirect_stdout(io.StringIO()):
            bulk = Path(tmp) / "cards.json"
            catalog = Path(tmp) / "cards.sexp"
            reviews = Path(tmp) / "reviews.csv"
            digest = hashlib.sha256(card["oracle_text"].encode()).hexdigest()
            reviews.write_text(f"oracle_id,oracle_sha256,ability,reason\nid1,{digest},(Card_draw 8),Printed eight\n")

            def check(source, abilities, approvals=reviews, complete=True):
                bulk.write_text(json.dumps([source]))
                catalog.write_text(compiler.card_to_sexp(source, abilities) + "\n")
                return audit_catalog.audit(catalog, bulk, fix=False, complete=complete, reviews=approvals)

            self.assertEqual(check(card, [draw], None), 1)
            self.assertEqual(check(card, [draw]), 0)
            self.assertEqual(check(dict(card, oracle_id="id2"), [draw]), 1)
            self.assertEqual(check(dict(card, oracle_text="Draw a card."), [draw]), 1)
            self.assertEqual(check(card, [dict(draw, amount=9)]), 1)
            self.assertEqual(check(card, []), 1)
            self.assertEqual(check(card, [], complete=False), 1)
            self.assertEqual(check(dict(card, oracle_id="id2"), [], complete=False), 0)

    def test_high_value_check_sums_simultaneous_mana(self):
        red, green = [
            compiler.ability_to_sexp({"kind": "mana_producer", "produces": color, "amount": 3})
            for color in ("R", "G")
        ]
        self.assertEqual(audit_catalog.large_outputs(red), [])
        both = f"{red} (Interaction Removal) {green} (Card_draw 8)"
        self.assertCountEqual(audit_catalog.large_outputs(both), [f"{red} {green}", "(Card_draw 8)"])

    def test_audit_detects_ramp_with_no_effect(self):
        card = dict(name="Reveal", type_line="Sorcery", legalities={"commander": "legal"})
        with tempfile.TemporaryDirectory() as tmp:
            bulk = Path(tmp) / "cards.json"
            bulk.write_text(json.dumps([card]))
            catalog = Path(tmp) / "cards.sexp"
            for lands, hand in ((0, 0), (1, 0), (0, 1)):
                ramp = dict(kind="ramp", lands_fetched=lands, to_hand=hand)
                catalog.write_text(compiler.card_to_sexp(card, [ramp]) + "\n")
                with contextlib.redirect_stdout(io.StringIO()) as captured:
                    result = audit_catalog.audit(catalog, bulk, fix=False, complete=True)
                self.assertEqual(result, int(lands + hand == 0))
                self.assertEqual("empty_ramp" in captured.getvalue(), lands + hand == 0)

    def test_complete_audit_checks_identity_and_metadata_even_on_empty_rows(self):
        cards = [
            {"name": name, "mana_cost": "{U}", "type_line": "Sorcery",
             "legalities": {"commander": "legal"}}
            for name in ("First", "Second")
        ]
        with tempfile.TemporaryDirectory() as tmp:
            bulk = Path(tmp) / "cards.json"
            bulk.write_text(json.dumps(cards))
            catalog = Path(tmp) / "cards.sexp"
            one, two = [compiler.card_to_sexp(card, []) + "\n" for card in cards]
            catalog.write_text(one)
            with contextlib.redirect_stdout(io.StringIO()):
                self.assertEqual(audit_catalog.audit(catalog, bulk, fix=False), 0)
                self.assertEqual(audit_catalog.audit(catalog, bulk, fix=False, complete=True), 1)
                catalog.write_text(two + one)
                self.assertEqual(audit_catalog.audit(catalog, bulk, fix=False, complete=True), 0)
            for wrong, reason in (
                (one + two + one, "duplicate"),
                (one + two.replace("Second", "Unknown"), "unknown"),
                (one + two.replace("(blue 1)", "(blue 0)"), "metadata"),
                (one + two + "bad line\n", "malformed"),
            ):
                with self.subTest(reason=reason):
                    catalog.write_text(wrong)
                    with contextlib.redirect_stdout(io.StringIO()) as captured:
                        self.assertEqual(audit_catalog.audit(catalog, bulk, fix=False, complete=True), 1)
                    self.assertIn(reason, captured.getvalue())

    def test_audit_repair_preserves_independent_roles_and_does_not_invent_mana(self):
        cards = [
            {"name": "Fetch", "oracle_text":
             "{T}, Sacrifice this land: Search your library for a basic land card, "
             "put it onto the battlefield tapped, then shuffle.\n{4}, {T}: Draw a card."},
            {"name": "Depths", "oracle_text": "{3}: Remove an ice counter from this land."},
        ]
        for card in cards:
            card.update(type_line="Land", legalities={"commander": "legal"})
        draw = {"kind": "card_draw", "amount": 1}
        ramp = {"kind": "ramp", "lands_fetched": 1, "basic_only": True}
        mana = {"kind": "mana_producer", "produces": "Any", "amount": 1}
        with tempfile.TemporaryDirectory() as tmp:
            bulk = Path(tmp) / "cards.json"
            bulk.write_text(json.dumps(cards))
            catalog = Path(tmp) / "cards.sexp"
            catalog.write_text(
                compiler.card_to_sexp(cards[0], [draw, ramp]) + "\n"
                + compiler.card_to_sexp(cards[1], [ramp]) + "\n"
            )
            with contextlib.redirect_stdout(io.StringIO()):
                self.assertEqual(audit_catalog.audit(catalog, bulk, fix=False), 1)
                self.assertEqual(audit_catalog.audit(catalog, bulk, fix=True), 0)
                self.assertEqual(audit_catalog.audit(catalog, bulk, fix=True), 0)
            self.assertEqual(catalog.read_text().splitlines(), [
                compiler.card_to_sexp(cards[0], [draw, mana, {"kind": "enters_tapped"}]),
                compiler.card_to_sexp(cards[1], []),
            ])

    def test_french_vanilla_creatures_skip_llm_while_defensive_or_triggered_cards_do_not(self):
        for text, expected in (
            ("Flying, vigilance", []),
            ("Flying\nDeathtouch, lifelink", []),
            ("Trample (This creature can deal excess combat damage to the player it's attacking.)\nHaste", [{"kind": "haste"}]),
            ("First strike, menace, prowess", []),
        ):
            with self.subTest(skip=text):
                card = {"name": "Test Creature", "type_line": "Creature — Angel", "oracle_text": text}
                abilities, needs_llm = compiler.deterministic_abilities(card)
                self.assertFalse(needs_llm)
                self.assertEqual(abilities, expected)

        for card in (
            {"name": "Baneslayer", "type_line": "Creature — Angel", "oracle_text": "Flying, protection from Demons"},
            {"name": "Protected", "type_line": "Creature — Beast", "oracle_text": "Hexproof, trample"},
            {"name": "Indest", "type_line": "Creature — Golem", "oracle_text": "Indestructible"},
            {"name": "Flanker", "type_line": "Creature — Knight", "oracle_text": "Flanking"},
            {"name": "Eldrazi", "type_line": "Creature — Eldrazi", "oracle_text": "Annihilator 2"},
            {"name": "Land Creature", "type_line": "Land Creature — Forest Dryad", "oracle_text": "Flying"},
            {"name": "DFC", "type_line": "Creature // Creature", "oracle_text": "Flying\n//\nDraw a card."},
            {"name": "Combined Type Line", "type_line": "Creature // Sorcery", "oracle_text": "Flying"},
            {"name": "Nested Parens", "type_line": "Creature — Elf", "oracle_text": "Flying (outer (inner) text)"},
            {"name": "Trigger", "type_line": "Creature — Elf", "oracle_text": "Flying\nWhen this creature enters, draw a card."},
        ):
            with self.subTest(keep_llm=card["name"]):
                _, needs_llm = compiler.deterministic_abilities(card)
                self.assertTrue(needs_llm)

    def test_post_model_json_reuses_keep_alive_connection_and_recovers_on_idle_close(self):
        accepted_count = 0
        request_count = 0
        closed_after_second = threading.Event()

        class KeepAliveHandler(http.server.BaseHTTPRequestHandler):
            protocol_version = "HTTP/1.1"

            def log_message(self, *_args):
                pass

            def do_POST(self):
                nonlocal request_count
                request_count += 1
                length = int(self.headers.get("Content-Length", "0"))
                self.rfile.read(length)
                data = json.dumps({"choices": [{"message": {"content": '{"abilities":[]}'}}]}).encode()
                self.send_response(200)
                self.send_header("Content-Length", str(len(data)))
                self.send_header("Connection", "keep-alive")
                self.end_headers()
                self.wfile.write(data)
                if request_count == 2:
                    # Simulate server idle-closing socket after sending response with keep-alive header.
                    self.close_connection = True

        class TrackingServer(http.server.ThreadingHTTPServer):
            def server_bind(self):
                socketserver.TCPServer.server_bind(self)
                host, port = self.server_address[:2]
                self.server_name = host
                self.server_port = port

            def get_request(self):
                nonlocal accepted_count
                accepted_count += 1
                return super().get_request()

            def shutdown_request(self, request):
                super().shutdown_request(request)
                if request_count == 2:
                    closed_after_second.set()

        compiler.close_all_connections()
        with TrackingServer(("127.0.0.1", 0), KeepAliveHandler) as server:
            thread = threading.Thread(target=server.serve_forever, args=(0.02,), daemon=True)
            thread.start()
            try:
                url = f"http://127.0.0.1:{server.server_port}/v1"
                # Two back-to-back calls on the same thread reuse a single TCP connection.
                for _ in range(2):
                    res = compiler.post_model_json(url, None, 5.0, {"messages": []})
                    self.assertIn("choices", res)
                self.assertEqual(accepted_count, 1)
                self.assertTrue(closed_after_second.wait(timeout=2.0))
                cached = getattr(compiler._THREAD_LOCAL_HTTP, "conn", None)
                self.assertIsNotNone(cached)
                readable, _, _ = select.select([cached.sock], [], [], 2.0)
                self.assertTrue(readable, "client socket did not observe server FIN in time")
                # Pre-send liveness probe detects server FIN and opens a fresh socket without retrying POST.
                res = compiler.post_model_json(url, None, 5.0, {"messages": []})
                self.assertIn("choices", res)
                self.assertEqual(accepted_count, 2)
                self.assertEqual(request_count, 3)
            finally:
                compiler.close_all_connections()
                server.shutdown()
                thread.join()

    def test_post_model_json_never_retries_post_on_timeout_or_incomplete_read(self):
        for failure in (
            TimeoutError("timed out"),
            http.client.IncompleteRead(b'{"choices":'),
            http.client.RemoteDisconnected("closed mid-response"),
        ):
            with self.subTest(failure=type(failure).__name__):
                compiler.close_all_connections()
                calls = {"requests": 0, "opened": 0, "closed": 0}

                class FakeResp:
                    def __init__(self, fail_read=False):
                        self.status = 200
                        self.will_close = False
                        self._fail_read = fail_read

                    def read(self):
                        if self._fail_read:
                            raise failure
                        return b'{"choices":[{"message":{"content":"{\\"abilities\\":[]}"}}]}'

                    def close(self):
                        pass

                class FakeConn:
                    def __init__(self):
                        self.sock = object()

                    def request(self, *_args, **_kwargs):
                        calls["requests"] += 1

                    def getresponse(self):
                        if calls["requests"] == 1:
                            return FakeResp(fail_read=False)
                        if isinstance(failure, http.client.IncompleteRead):
                            return FakeResp(fail_read=True)
                        raise failure

                    def close(self):
                        calls["closed"] += 1
                        self.sock = None

                def opener(*_args, **_kwargs):
                    calls["opened"] += 1
                    return FakeConn()

                with mock.patch.object(compiler, "_open_model_connection", side_effect=opener), \
                        mock.patch.object(compiler, "_is_connection_idle_healthy", return_value=True):
                    compiler.post_model_json("http://127.0.0.1:18655/v1", None, 5.0, {"messages": []})
                    self.assertEqual(calls["requests"], 1)
                    with self.assertRaisesRegex(ValueError, "connection or certificate"):
                        compiler.post_model_json("http://127.0.0.1:18655/v1", None, 5.0, {"messages": []})
                    # Exactly 1 POST for the failed call (total 2), never retried!
                    self.assertEqual(calls["requests"], 2)
                    self.assertEqual(calls["opened"], 1)
                    self.assertEqual(calls["closed"], 1)
                    self.assertIsNone(getattr(compiler._THREAD_LOCAL_HTTP, "conn", None))

    def test_post_model_json_rejects_escaped_credential_echo_and_sslkeylogfile_pooling(self):
        secret = "secret_token_123"
        # JSON-escaped version of secret ("s" -> \u0073) bypasses raw-bytes check but not decoded check.
        escaped = "\\u0073" + secret[1:]
        escaped_body = f'{{"choices":[{{"message":{{"content":"{escaped}"}}}}]}}'.encode()

        class FakeConn:
            def __init__(self, body, status=200):
                self.sock = object()
                self._body = body
                self._status = status
                self.closed = False

            def request(self, *_args, **_kwargs):
                pass

            def getresponse(self):
                conn = self

                class Resp:
                    status = conn._status
                    will_close = False

                    def read(self):
                        return conn._body

                    def close(self):
                        pass

                return Resp()

            def close(self):
                self.closed = True
                self.sock = None

        compiler.close_all_connections()
        echo_conn = FakeConn(escaped_body)
        with mock.patch.object(compiler, "_open_model_connection", return_value=echo_conn):
            with self.assertRaisesRegex(ValueError, "echoed a credential"):
                compiler.post_model_json("https://models.example.com/v1", secret, 5.0, {"messages": []})
        self.assertTrue(echo_conn.closed)
        self.assertIsNone(getattr(compiler._THREAD_LOCAL_HTTP, "conn", None))

        # Non-2xx discards pooled connection
        err_conn = FakeConn(b"bad", status=500)
        with mock.patch.object(compiler, "_open_model_connection", return_value=err_conn):
            with self.assertRaisesRegex(ValueError, "HTTP 500"):
                compiler.post_model_json("https://models.example.com/v1", secret, 5.0, {"messages": []})
        self.assertTrue(err_conn.closed)
        self.assertIsNone(getattr(compiler._THREAD_LOCAL_HTTP, "conn", None))

        # Non-UTF-8 body (UnicodeDecodeError, not UTF-16 BOM) discards connection cleanly via finally
        bad_utf8_conn = FakeConn(b'{"x":"\xff"}')
        with mock.patch.object(compiler, "_open_model_connection", return_value=bad_utf8_conn):
            with self.assertRaisesRegex(ValueError, "invalid JSON"):
                compiler.post_model_json("https://models.example.com/v1", secret, 5.0, {"messages": []})
        self.assertTrue(bad_utf8_conn.closed)
        self.assertIsNone(getattr(compiler._THREAD_LOCAL_HTTP, "conn", None))

        # Double-JSON-escaped credential inside message.content is rejected by classify_with_llm
        # and drops the pooled connection.
        inner_escaped = f'{{"abilities": "{escaped}"}}'
        envelope = json.dumps({"choices": [{"message": {"content": inner_escaped}}]}).encode()
        double_conn = FakeConn(envelope)
        with mock.patch.dict(os.environ, {}, clear=False):
            os.environ.pop("SSLKEYLOGFILE", None)
            with mock.patch.object(compiler, "_open_model_connection", return_value=double_conn):
                with self.assertRaisesRegex(ValueError, "echoed a credential"):
                    compiler.classify_with_llm(
                        {"name": "Test"},
                        base_url="https://models.example.com/v1",
                        model="test",
                        api_key=secret,
                        timeout=5.0,
                        max_tokens=256,
                        reasoning_effort=None,
                    )
        self.assertTrue(double_conn.closed)
        self.assertIsNone(getattr(compiler._THREAD_LOCAL_HTTP, "conn", None))

        # SSLKEYLOGFILE disables pooling; CA file fingerprint changes invalidate pooled connections.
        ok_body = b'{"choices":[{"message":{"content":"{\\"abilities\\":[]}"}}]}'
        with tempfile.TemporaryDirectory() as tmp:
            ca_file = Path(tmp) / "ca.pem"
            ca_file.write_text("cert-v1", encoding="utf-8")
            conns = [FakeConn(ok_body), FakeConn(ok_body), FakeConn(ok_body)]
            with mock.patch.dict(os.environ, {"SSL_CERT_FILE": str(ca_file)}, clear=False):
                os.environ.pop("SSLKEYLOGFILE", None)
                with mock.patch.object(compiler, "_open_model_connection", side_effect=conns), \
                        mock.patch.object(compiler, "_is_connection_idle_healthy", return_value=True):
                    with mock.patch.dict(os.environ, {"SSLKEYLOGFILE": "/tmp/keylog.txt"}):
                        compiler.post_model_json("https://models.example.com/v1", secret, 5.0, {"messages": []})
                    self.assertTrue(conns[0].closed)
                    self.assertIsNone(getattr(compiler._THREAD_LOCAL_HTTP, "conn", None))

                    compiler.post_model_json("https://models.example.com/v1", secret, 5.0, {"messages": []})
                    self.assertFalse(conns[1].closed)

                    # Mutating CA file size/mtime invalidates conns[1] and opens conns[2]
                    ca_file.write_text("cert-v2-updated", encoding="utf-8")
                    compiler.post_model_json("https://models.example.com/v1", secret, 5.0, {"messages": []})
                    self.assertTrue(conns[1].closed)
                    self.assertFalse(conns[2].closed)
            compiler.close_all_connections()
            self.assertTrue(conns[2].closed)

        # extract_json_object error never echoes untrusted response text
        with self.assertRaises(ValueError) as ctx:
            compiler.extract_json_object(f"not json {secret}")
        self.assertNotIn(secret, str(ctx.exception))


if __name__ == "__main__":
    unittest.main()

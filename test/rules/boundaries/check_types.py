"""Check public DSL types and private continuation codecs without running a game."""

import concurrent.futures
import os
from pathlib import Path
import subprocess
import sys
import tempfile


compiler, interfaces, sexplib = sys.argv[1:]
preamble = """open Quadrille_rules
open Cr_types
open Cr_card_dsl.Core_effect
"""


def run_check(tmp_dir, idx, source, expected=None):
    path = tmp_dir / f"Probe_{idx}.ml"
    path.write_text(preamble + source + "\n")
    result = subprocess.run(
        [compiler, "-stop-after", "typing", "-I", interfaces, "-I", str(Path(sexplib).parent), str(path)],
        capture_output=True, text=True, check=False,
    )
    if expected is None:
        if result.returncode != 0:
            raise AssertionError(f"{source}\n{result.stderr}")
    elif result.returncode == 0 or expected not in result.stderr:
        raise AssertionError(f"{source}\nExpected type error for {expected}\n{result.stderr}")


cases = []


def check(_path, source, expected=None):
    cases.append((source, expected))


with tempfile.TemporaryDirectory() as tmp:
    tmp_dir = Path(tmp)
    path = tmp_dir / "Probe.ml"
    check(path, """
let _ = Deal_damage (Target (`Creature (Controlled_by Opponent)), Const 1)
let _ = Draw (Target (`Player You), Const 1)
let _ = Move_object (From_graveyard (`Own_gy_card Any, `Hand))
let _ = Move_object (Reanimate {target = `Gy_permanent Any; tapped = false})
let _ = Cr_card_dsl.Spell.Permanent_aura {enchant = `Permanent Any}
let _ = Cr_card_dsl.Effect.Special Chaos_warp
let _ = Cr_card_dsl.Effect.Core (Sequence [May (Draw (Controller, X))])
let grant : Continuous_grant.t =
  {cond = Always; filter = Attached_to_source;
   mods = [Remove_all_abilities; Set_base_pt (Const 1, Const 1)]}
let _ = Cr_card_dsl.Static_def.Continuous_grant grant
let _ = Token_ability.Continuous_grant grant
let _ = Schedule_delayed_trigger
  {event = Step Upkeep; whose = Any; controller = Controller; source_zone = None;
   label = "Later"; body = Draw (Controller, Const 1)}
let _ = Schedule_delayed_trigger
  {event = Attacks_until_next_turn {include_planeswalkers = true}; whose = You;
   controller = Controller; source_zone = None; label = "Attack";
   body = Apply_continuous {target = Event_permanent; duration = Until_end_of_turn;
   mods = [Modify_pt (Const (-1), Const 0)]}}
let _ = Create_token {who = Controller; tokens = `Investigate; count = Const 1}
let _ = Cr_card_dsl.Static_def.Replace_tokens
  {subtypes = [Clue]; instead = Cr_card_dsl.Token_spec.[food; clue]}
let read_object (o : Cr_object.t) : Printed_characteristics.t = o.printed
let read_evaluated (e : Evaluated_characteristics.t) = e.types, e.subtypes, e.power, e.keywords
""")
    # Require working encoders AND decoders, including nested frames and
    # generic suspended-state containers. A sexp_of annotation by itself
    # would not guarantee a resumable representation.
    check(path, """
module State = Quadrille_rules__Cr_engine_state
let resume (c : State.choice_continuation) : State.choice_continuation =
  State.choice_continuation_of_sexp (State.sexp_of_choice_continuation c)
let step (s : State.step_frame) : State.step_frame =
  State.step_frame_of_sexp (State.sexp_of_step_frame s)
let context (r : State.resolution_context) : State.resolution_context =
  State.resolution_context_of_sexp (State.sexp_of_resolution_context r)
let delayed (d : State.Delayed_trigger.t) : State.Delayed_trigger.t =
  State.Delayed_trigger.t_of_sexp (State.Delayed_trigger.sexp_of_t d)
let perm (p : State.Play_permission.t) : State.Play_permission.t =
  State.Play_permission.t_of_sexp (State.Play_permission.sexp_of_t p)
let batch (b : State.trigger_batch) : State.trigger_batch =
  State.trigger_batch_of_sexp (State.sexp_of_trigger_batch b)
let phase (pr : State.phase_return) : State.phase_return =
  State.phase_return_of_sexp (State.sexp_of_phase_return pr)
let pending (s : State.t) : State.step_frame list = s.pending_steps
""")
    check(path, "let _ = Quadrille_rules__Cr_engine_state.after_choice", "Unbound value")
    check(path, "let _ = Quadrille_rules__Cr_engine_state.Resume_choice", "Unbound constructor")
    for expression, domain in [
        ("Deal_damage (Target `No_target, Const 2)", "damageable"),
        ("Deal_damage (Target (`Spell Object_filter.Any), Const 2)", "damageable"),
        ("Deal_damage (Target (`Permanent Object_filter.Any), Const 2)", "damageable"),
        ("Draw (Target (`Permanent Object_filter.Any), Const 1)", "player"),
        ("Draw (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)", "player"),
        ("Move_object (From_graveyard (`Gy_card Object_filter.Any, `Hand))", "own_gy_card"),
        ("Move_object (Reanimate {target = `Gy_card Object_filter.Any; tapped = false})", "gy_permanent"),
        ("Grant_play_permission {cards = Graveyard_card (`Gy_card Object_filter.Any); lands = false; duration = While_in_zone; free_cast = true; stack_exit = Normal}", "own_gy_card"),
        ("Move_object (Permanent (`Player Player_rel.Any, Exile))", "permanent"),
        ("Apply_continuous {target = Target (`Spell Object_filter.Any); mods = [Cant_block]; duration = Until_end_of_turn}", "permanent"),
        ("Discard {who = Target (`Creature Object_filter.Any); count = Const 1; filter = Any}", "player"),
        ("Cr_card_dsl.Spell.Permanent_aura {enchant = `Player Player_rel.Any}", "permanent"),
    ]:
        check(path, "let _ = " + expression, "Target_spec." + domain)
    check(path, "let _ = Counter_spell {target = `Creature Object_filter.Any; unless_pay = None}",
          "does not allow tag(s) `Creature")
    # A built-in can select the outer wrapper. An instruction, including a
    # future trigger or Saga chapter, can never hide a quarantined operation.
    for expression in [
        "Cr_card_dsl.Effect.Core (Special Chaos_warp)",
        "Sequence [Special Chaos_warp]",
        "May (Cr_card_dsl.Special_effect.Chaos_warp)",
        "If {cond = Check Always; then_ = Nop; else_ = Special Chaos_warp}",
        'Modal {header = "Pick"; presentation = `Printed; min_choices = 1; max_choices = 1; modes = ["One", Special Chaos_warp]}',
        'Schedule_delayed_trigger {event = Step Upkeep; whose = Any; controller = Controller; source_zone = None; label = "Later"; body = Special Chaos_warp}',
        'Reflexive_sacrifice {filter = Any; count = `X; label = "Next"; body = Special Chaos_warp}',
        "Cr_card_dsl.Static_def.Saga_chapters [Special Chaos_warp]",
    ]:
        check(path, "let _ = " + expression, "Core_effect.t")
    check(path, "let _ = Cr_card_dsl.Core_effect.Special Chaos_warp", "Unbound constructor")
    check(path, "let _ = Cr_card_dsl.Static_def.Continuous_grant "
          "{cond = Always; filter = Self; mods = [Special Krrik_phyrexian_black]}",
          "Static_mod.t")
    for typ, removed in [
        ("Cr_object.t", ["exiled_playable_by", "designation", "chosen_label", "cant_block_this_turn", "cant_be_blocked_this_turn"]),
        ("Evaluated_characteristics.t", ["mantle_pump", "free_equip", "paired_damage_draw",
                                          "extra_mana_ability_colorless", "sokratic_dialogue", "can_switch_pt"]),
        ("Mana_pool.t", ["persistent_r"]),
    ]:
        for field in removed:
            check(path, f"let read (o : {typ}) = o.{field}", f"no field {field}")
    check(path, "let read_object (o : Cr_object.t) = o.oracle.types", "no field oracle")
    check(path, "let read_object (o : Cr_object.t) : Evaluated_characteristics.t = o.printed",
          "Printed_characteristics.t")
    for field in ["types", "subtypes", "power", "toughness", "keywords", "oracle"]:
        check(path, f"let read_object (o : Cr_object.t) = o.printed.{field}", f"Unbound record field {field}")

    max_workers = min(8, os.cpu_count() or 4)
    with concurrent.futures.ThreadPoolExecutor(max_workers=max_workers) as pool:
        futures = [
            pool.submit(run_check, tmp_dir, idx, source, expected)
            for idx, (source, expected) in enumerate(cases)
        ]
        for fut in futures:
            fut.result()

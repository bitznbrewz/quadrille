# Two open regression cases

Both cases failed at `e9cca04` on the `oxcaml` switch. They use [Audit_scenario](../../test/rules/audit_scenario.ml) with engine invariants enabled, fixed inputs, real actions and per-viewer checks. The first case should end at power three for both starting values. The second should fail validation before play. They are separate from the passing regression suite.

Run from the repository root to try both. The command creates a temporary inline test only if its path is unused and removes it after Dune exits. Expect two failures on the handoff revision. Move each test to its owning suite when fixing it.

```sh
python3 - <<'PY'
from pathlib import Path
from subprocess import run
doc = Path("docs/rules-audit/counterexamples.md").read_text()
block = doc.split("\n```ocaml\n", 1)[1].split("\n```\n", 1)[0]
probe = Path("test/rules/closing_evidence_test.ml")
with probe.open("x") as f:
    f.write(block + "\n")
try:
    result = run(["opam", "exec", "--switch=oxcaml", "--", "dune", "runtest", "test/rules"])
    raise SystemExit(result.returncode)
finally:
    probe.unlink()
PY
```

| Case | Actual result | Positive and negative controls for the fix |
| --- | --- | --- |
| R43 · CR 104.4b, 603.4, 608.2a, 733.3–5 | Power 51 ends at 3 and 89 life. Power 52 draws at 4 and 89 life. The next resolution would end at 3 and 90 life. | Move the relevant power to another creature. Keep the mandatory, optional and finite controls in [mandatory_loop_test](../../test/rules/mandatory_loop_test.ml). |
| R49 · CR 115.1a, 601.2c, 608.2b–c | The validated spell is `Full`, spends red and reaches the graveyard. All four players remain at 40. | Accept a legal player target and verify 37 life. Reject the same effect with a spell target. Also try a nested sequence, an activation and a trigger that uses its affected player without a target. |

```ocaml
open! Core
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test

let%test_unit "CR 104.4b, 603.4. A power countdown can end after 49 resolutions" =
  List.iter [ 51; 52 ] ~f:(fun start ->
    let name = "Power countdown" in
    let oracle = Cr_rules_test.mk_card ~power:2 ~toughness:2 name in
    let d =
      Ability_target_test.trigger
        name
        On_you_gain_life
        No_target
        (Sequence [ Pump_self_eot (-1, 0); Gain_life 1 ])
    in
    let tr = List.hd_exn d.triggers in
    let def =
      { d with
        triggers = [ { tr with condition = Controller_controls_power_four_or_more } ]
      }
    in
    let checked, _ =
      Cr_engine.validate_card_def ~oracle def
      |> Result.map_error ~f:(String.concat ~sep:" ")
      |> Result.ok_or_failwith
    in
    let t = engine ~extra_defs:(String.Map.singleton name checked) () in
    let source = A.put t oracle in
    Cr_object.add_counters source Plus_one (start - 2);
    ignore (A.put t (from_catalog "Soul Warden") : Cr_object.t);
    I.add_mana t Seat_0 (Color W) 1;
    cast t Seat_0 (I.put_in_hand t ~owner:Seat_0 (card "Children of Korlis"));
    let rec run n =
      if n = 0 then failwith "priority bound";
      match Cr_engine.advance t with
      | Needs_decision { seat; prompt = Priority _; _ } ->
        I.check_hidden_info_invariant t;
        if not (List.is_empty (I.stack_entries t))
        then (
          pass t seat;
          run (n - 1))
      | Finished (Draw_loop_detected _) ->
        failwithf "false draw from %d with power %d" start (A.power t source) ()
      | _ -> failwith "unexpected prompt"
    in
    run 220;
    [%test_eq: int] 3 (A.power t source);
    [%test_eq: int] (41 + start - 3) (I.life t Seat_0))
;;

let%test_unit "An unbound damage target should be rejected when validating a new spell" =
  let name = "Missing target" in
  let oracle = Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ R ] name in
  let def = Ability_target_test.spell name No_target (Deal_damage_to_target 3) in
  match Cr_engine.validate_card_def ~oracle def with
  | Error _ -> ()
  | Ok (accepted, _) ->
    let t = engine ~extra_defs:(String.Map.singleton name accepted) () in
    let spell = I.put_in_hand t ~owner:Seat_0 oracle in
    I.add_mana t Seat_0 (Color R) 1;
    cast t Seat_0 spell;
    settle t;
    I.check_hidden_info_invariant t;
    failwithf
      "accepted %s with card in %s, life %s"
      (Cr_card_dsl.Coverage_tier.to_string accepted.coverage)
      (Zone.to_string spell.zone)
      (String.concat
         ~sep:","
         (List.map (I.seats t) ~f:(fun seat -> Int.to_string (I.life t seat))))
      ()
;;
```

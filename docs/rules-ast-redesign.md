# Rules Engine AST & Type Redesign Plan

**Status:** Draft for review (baseline: `main` at `533207f`, post-rules-audit R1–R52)  
**Target scope:** 500–2,000+ Commander cards for friend tabletop play, including high-interaction / wacky combo decks, with the AST serving as the exact compilation target for `card_compiler_ir.ml` (Sparky).  
**Execution model:** Neon orchestrates, audits diffs, and enforces type invariants; **Astra (`codex` / `gpt-6.3-astra`)** implements one sequential stage at a time on a dedicated branch (`refactor/rules-ast-redesign`) using `high` effort for bounded stages and `persistent` for large migrations.

---

## Why we are doing this (in plain English)

After 137 commits of rules auditing (`R1–R52`), `Cr_engine` has an extraordinarily valuable **85-file deterministic regression suite** and rock-solid mana/layer subsystems (`cr_mana.ml`, `cr_layers.ml`). However, the audit exposed four structural flaws in the engine's data model that make every new card and interaction unnecessarily fragile:

1. **Invalid cards and cast plans are representable in OCaml.**
   - `Card_def.t` stores `spell_target : Target_spec.t` and `spell_effect : Effect.t` as two disconnected fields. As a result, `No_target` paired with `Deal_damage_to_target 3` compiled cleanly and passed validation as `Full` (backlog P0 `R49`).
   - One boolean (`use_overload : bool`) is overloaded via `match obj.oracle.name` in `cr_engine_targeting.ml:24-67` to mean **six unrelated Magic mechanics**: Overload, Split-card half (`Revival // Revenge`), MDFC back face (`Birgi // Harnfel`), Warp (`Haliya`), Disguise (`Coveted Falcon`), and Offspring (`Coruscation Mage`).
   - `{X}` can be bound independently in overload, channel, cycling, and `additional_pay_x_life`.
2. **Engine code bypasses Layer 1–7 evaluation and matches card names by string.**
   - 34 `String.equal ... name` / `match ... name` checks live inside `cr_engine*.ml`, breaking whenever a card is copied, turned face-down, or stripped of abilities (`Dress Down`, `Imprisoned in the Moon`, `Humility`).
   - Gameplay modules can freely read `obj.oracle.*` (printed characteristics) instead of Layer 1–7 `Evaluated_characteristics.t`.
3. **192 single-use opcodes instead of ~40 reusable Lego bricks.**
   - Across 506 registered cards, there are **192 `Effect.t` constructors** (used 573 times, ~3.0 uses each) and **72 `Trigger_event.t` constructors** (used 210 times, ~2.9 uses each).
   - Meanwhile, `cr_engine_eval.ml:90-186` already maps 17 different bespoke `Static_def` variants (`Darksteel_mutation_aura`, `Imprisoned_in_the_moon_aura`, `Blood_moon_nonbasics_mountains`, `Humility_all_creatures_1_1`, `Dress_down_remove_abilities`, `Lord_buff`, etc.) down to the **exact same** `Cr_layers.Modification.t` primitives!
   - `cr_card_validator.ml:310-429` maintains a 120-line runtime blacklist of card-specific `Effect.t` constructors forbidden in compiled defs, because built-in one-offs share the exact same type as the general compiler IR.
4. **Mutable state + closure continuations.**
   - `player_state` carries card-specific mutable fields (`bauble_draws`, `denial_draws`, `locust_returns`, `great_work_access`, `teferis_protection_active`), and `Cr_object.t` carries ~30 mutable fields (`chosen_label` used for both Struggle for Project Purity and `"Urza"`).
   - 104 `after_choice` / `Resume_choice` sites suspend resolution using opaque OCaml closures (`int list -> unit`) rather than serializable data frames.

**Design principle:** Make illegal states unrepresentable in OCaml, separate the clean ~40-brick compiler AST from the small quarantine of genuinely bespoke cards, and use the existing 85-file test suite as our non-negotiable guardrail.

---

## Sacred Contracts vs. Clean-Sheet Freedom

**Sacred (must NOT break without explicit versioning/approval):**
- All 85+ rules tests in `test/rules/`, plus `test/pod/` and `test/table_server/` (expected CR gameplay outcomes must be preserved; tests that directly construct internal `Cr_card_dsl` records should be migrated cleanly to the new types, never weakened).
- `Event.Payload.t` `bin_io` tag order in `lib/protocol/event.ml` (append-only).
- `Async_rpc` versions in `lib/protocol/rpc_protocol.ml` and wire fixtures in `web/src/__tests__/ocaml_wire_fixtures.generated.ts`.
- Determinism rules in `AGENTS.md` (zero ambient randomness/time, sibling `.mli` for every `.ml` under `lib/*/`).
- `catalogs/edh_staples.sexp` remains `.sexp` and untouched.

**Explicitly NOT sacred (Astra is mandated to delete and replace cleanly):**
- Internal `Cr_card_dsl` types (`Card_def.t`, `Effect.t`, `Target_spec.t`, `Trigger_event.t`, `Static_def.t`, `Mdfc_land_side.t`).
- Internal casting/state plumbing (`spell_form`, `use_overload`, `internal_action`, card-specific mutable fields on `player_state` / `Cr_object.t`).
- `card_compiler_ir.ml` JSON schema — bump an explicit `schema_version` integer on stored/cached compiled card overlays so old schemas fail loudly instead of silently misparsing.
- Do **not** add backwards-compatibility shims for old internal DSL constructors; migrate all callers and the 506 built-in definitions cleanly.

---

## Stage Overview & Astra Effort Budget

| Stage | Goal | Key Files | Astra Effort | Expected Diff Shape |
|---|---|---|---|---|
| **Stage 1** | Strict R3 import boundary (`Goldfish` vs `Rules`) + `schema_version` envelope | `deck.ml`, `rules_deck.ml`, `room_rules_lobby.ml`, `pod_cli.ml`, `cr_card_dsl.ml` | `high` | Small, sharp (~400–800 LOC) |
| **Stage 2** | Typed `Cast_plan` + Bound Targets & Single `X` (kills R41/R49/R50/R52 by construction) | `cr_card_dsl.mli/.ml`, `cr_card_validator.ml`, `cr_engine_targeting.ml`, `cr_engine_stack.ml`, `card_compiler_ir.ml` | `persistent` | Large (touches all 506 defs + targeting/stack) |
| **Stage 3** | Opaque `Printed` vs `Evaluated` + Unified `Object_filter` & `Event_spec` + delete 34 card-name string checks | `cr_types.mli/.ml`, `cr_layers.mli/.ml`, `cr_engine_eval.ml`, `cr_engine_zones.ml`, `cr_engine_targeting.ml` | `persistent` | Large (touches eval, layers, triggers, filters) |
| **Stage 4** | Compositional Core `Effect` & `Static` AST (~40 bricks) + `Special_effect` quarantine + generic `Delayed_trigger`/`Play_permission` | `cr_card_dsl.mli/.ml`, `cr_engine_effects.ml`, `cr_engine_state.mli/.ml`, `card_compiler_ir.ml` | `persistent` | Largest (collapses 192 effects → ~40 + quarantine) |
| **Stage 5** | Transactional `apply_action` rollback + Defunctionalized `Step_frame` continuations + Quickcheck AST law tests | `cr_engine_state.mli/.ml`, `cr_engine.ml`, `cr_engine_effects.ml`, `test/rules/cr_quickcheck_test.ml` | `high` → `persistent` | Medium-large (dramatically smaller after Stage 4) |

*(Note: After Stage 1, we will also fix the remaining P0 R43 loop-detection false-draw bug from `docs/rules-audit/backlog.md` either as a small standalone `high` task or folded into Stage 5's state/progress cleanup.)*

---

## Stage 1: Strict R3 Boundary & Versioned Card Overlays (`high`)

**Plain-English goal:** Stop the rules engine from ever silently pretending an uncompiled catalog card (like *Scrap Mastery* or *Phyrexian Obliterator*) works by guessing from its goldfish role. Also add a version tag to compiled card definitions so future AST upgrades can't silently misload old cached cards.

### Concrete changes
1. **Explicit resolution tier at the type level in `Cr_card_dsl`:**
   ```ocaml
   module Resolution : sig
     type t =
       | Builtin of Card_def.t
       | Compiled of Card_def.t   (* passed Cr_card_validator *)
       | Fallback of Card_def.t   (* approximate goldfish/heuristic only *)
   end

   val resolve : ?extra_defs:Card_def.t String.Map.t -> Card.Oracle_card.t -> Resolution.t
   ```
   - Add `Deck_support.check : ?extra_defs:... -> Deck.t -> [ `Supported | `Unsupported of string list ]`.
   - **Strict rules-enforced callers** (`room_rules_lobby.ml` start/ready/bot-fill, `pod_cli.ml serve`) reject `Fallback` cards with the exact list of unsupported card names.
   - **Approximate simulation callers** (`pod_cli.ml sim`, `lib/refine/`, `lib/goldfish/`) explicitly opt into `~allow_fallback:true` and print the affected names.
   - **Presets:** Exclude Aesi (43 fallbacks) and Prosper (51 fallbacks) from automatic strict-rules bot fills while keeping them selectable in manual/goldfish modes (and displaying their unsupported count clearly in the rules lobby).
2. **Schema version envelope for serialized `Card_def`:**
   - Wrap stored/cached compiled card overlays (`card_compiler_ir.ml`, `Card_def.yojson_of_t` / `sexp_of_t`) with `schema_version : int` (starting at `2`, bumped on Stage 2/3/4 changes). Reject mismatched versions with a clean recompile signal.

### Acceptance criteria
- Starting a strict rules lobby match with *Scrap Mastery*, *Phyrexian Obliterator*, or *Abrade* without a validated overlay fails cleanly naming the cards.
- Built-ins, validated overlays, and validated vanilla cards pass; `pod sim`, `pod eval`, `lib/goldfish/`, and synthetic `Cr_engine.Inspect` tests remain unaffected.

---

## Stage 2: Typed `Cast_plan` + Bound Targets & Single `X` (`persistent`)

**Plain-English goal:** Delete the `use_overload` checkbox and make it a **compile error** in OCaml to pair a targeted effect (like "deal 3 damage to target") with `No_target` or the wrong kind of target (like targeting a creature for "target player draws 2"). Also make multi-face cards (Split, MDFC, Disguise) real typed faces instead of `String.equal def.name` hacks.

### Concrete OCaml types

#### 1. Explicit Multi-Face & Casting Model (replaces `use_overload`, `spell_form`, `mdfc_land`, and 4 ad-hoc cast booleans)
```ocaml
module Face_def : sig
  type kind =
    | Primary
    | Split_half of string        (* e.g. Revenge *)
    | Mdfc_back of string         (* e.g. Harnfel, Horn of Bounty; or MDFC land *)
    | Transform_back of string    (* e.g. Heliod, the Warped Eclipse; The Great Work *)
    | Face_down_disguise          (* 2/2 colorless creature, Ward {2}, no rules name *)

  type t =
    { kind : kind
    ; name : string
    ; mana_cost : Cr_mana_cost.t option
    ; types : Card.Card_type.t list
    ; subtypes : Subtype.t list
    ; colors : Card.Color.t list option  (* Some for color indicator / back faces *)
    ; keywords : Cr_keyword.t list
    ; power : int option
    ; toughness : int option
    ; oracle_text : string
    ; rules : Face_rules.t
    }
end

module Alt_cost : sig
  (* CR 118.9a: at most ONE alternative cost per Cast_plan — enforced by option! *)
  type t =
    | Overload of { cost : Cr_mana_cost.t; effect : Untargeted_effect.t }
    | Flashback of Cr_mana_cost.t
    | Warp of { cost : Cr_mana_cost.t; exile_at_end_step : bool }
    | Disguise of Cr_mana_cost.t
    | Free_if_commander           (* Fierce Guardianship *)
    | Without_paying_mana_cost    (* Urza, Emry/free-cast permissions *)
    | Bolas_citadel_life          (* Pay life equal to mana value *)
end

module Additional_cost : sig
  (* CR 118.8: composable with Alt_cost! *)
  type t =
    | Offspring of Cr_mana_cost.t
    | Pay_life_or_discard of { life : int }   (* Bitter Triumph *)
    | Pay_x_life                              (* Toxic Deluge — shares the single Cast_plan.x *)
    | Retrace_discard_land
    | Sacrifice_choice of { filter : Object_filter.t; count : int }
end

module Cast_plan : sig
  type t =
    { obj_id : Ids.Card_instance_id.t
    ; from_zone : Zone.t
    ; face : Face_def.kind
    ; alt_cost : Alt_cost.t option          (* <= 1 guaranteed by type *)
    ; additional_costs : Additional_cost.t list
    ; chosen_x : int option                 (* ONE X binding shared by cost + effect *)
    ; targets : Bound_targets.t
    }
end
```

**Before vs. After on real cards:**
- **Coruscation Mage (Offspring):** Previously stuffed `(cost, Offspring_token)` into `def.overload` and used `use_overload = true` — which made Bolas's Citadel refuse Offspring and Urza grant it for free. Now Offspring is an `Additional_cost.t`, so CR 118.8 (additional cost + alternative cost allowed) works automatically for *every* alternative cost source.
- **Revival // Revenge & Birgi // Harnfel:** Previously constructed fake `Card.Oracle_card.t` records inside `cr_engine_targeting.ml:34-57` via `String.equal def.name`. Now they are simply `Face_def.t` entries (`Split_half` / `Mdfc_back`) on `Card_def.t`.
- **Coveted Falcon (Disguise):** Uses `Face_down_disguise` + `Alt_cost.Disguise`. Cannot ever be mislabeled "Overload".

#### 2. Bound Targets (makes `No_target` + `Deal_damage_to_target 3` unrepresentable)
Instead of `spell_target : Target_spec.t` and `spell_effect : Effect.t` sitting as two unlinked fields, **targets live inside typed slots bound to the effect that consumes them**:

```ocaml
module Target_domain : sig
  (* What kind of game entity a target slot resolves to *)
  type player_ref = [ `Player ]
  type permanent_ref = [ `Permanent ]
  type damageable_ref = [ `Player | `Permanent ]
  type spell_ref = [ `Spell ]
  type gy_card_ref = [ `Gy_card ]
end

module Recipient : sig
  (* Explicit distinction between a chosen target vs. an event-derived recipient (R49!) *)
  type player =
    | Controller
    | Target_player of Target_id.t
    | Event_affected_player
    | Each_player
    | Each_opponent

  type damageable =
    | Target_any of Target_id.t
    | Target_permanent of Target_id.t
    | Event_subject_permanent
    | Event_affected_player
    | Controller
end

module Targeted_body : sig
  (* Declares the target slots required by a spell/ability/mode/channel, paired with its effect *)
  type t =
    { slots : (Target_id.t * Target_slot.t) list
    ; effect : Effect.t
    }
end
```
Even better: provide **smart constructors / phantom-typed combinators** in `Cr_card_dsl` for OCaml definitions (`spell_no_target`, `spell_targeting_creature (fun tgt -> ...)`, `spell_targeting_player (fun plr -> ...)`, `spell_targeting_any (fun any -> ...)`), so:
- In OCaml (`cr_card_dsl.ml`), you **literally cannot write** `Deal_damage_to_target` without holding a `damageable Target_ref.t`, and you cannot pass a `creature Target_ref.t` to `Player_draws`!
- In `card_compiler_ir.ml` (JSON lowering for Sparky) and `cr_card_validator.ml`, lowering checks every `Target_id.t` against the declared `slots` with an **exhaustive** match on `Effect.t` — zero missing targets, zero wrong-domain targets, zero dangling `X` references, and Aura cards use an explicit `Permanent_aura of { enchant : Object_filter.t; ... }` variant instead of an optional `aura_target` field that can be forgotten (`R49`)!

### Acceptance criteria
- `use_overload` is completely deleted from `cr_card_dsl`, `cr_engine_state`, `cr_engine_targeting`, and `cr_engine_stack`.
- The `String.equal def.name "Revival" | "Birgi..." | "Coveted Falcon"` switch in `spell_form` is deleted.
- All 4 `R49` P0/P1 counterexamples from `docs/rules-audit/backlog.md` (`No_target` + damage, `Target_creature` + player draw, Aura without enchant filter, dual-X in overload/channel/cycling) are rejected structurally (compile error in OCaml, hard validation error in JSON IR).
- Full test suite + seed-42 replay + wire checks pass.

---

## Stage 3: Opaque `Printed` vs. `Evaluated` + Unified Filter & Trigger AST (`persistent`)

**Plain-English goal:** Stop gameplay code from accidentally reading a card's printed text instead of its current Layer 1–7 characteristics (after `Dress Down`, `Imprisoned in the Moon`, `Blood Moon`, `Humility`), collapse 128 flat filter/trigger enums into ~20 composable Lego bricks, and delete the 34 card-name string checks inside the engine.

### Concrete OCaml changes

#### 1. Seal `Cr_object`'s printed characteristics behind OCaml module encapsulation (typechecker-enforced, no regex)
- In `cr_types.mli`:
  - Make printed characteristics an **opaque abstract type** (`Printed_characteristics.t`), NOT an open record field `obj.oracle : Card.Oracle_card.t` that any module can dot into.
  - Expose an explicit, narrow escape hatch (`Printed_characteristics.For_layers_and_view.to_oracle`) and restrict `cr_engine_combat.ml`, `cr_engine_effects.ml`, `cr_engine_targeting.ml`, and `cr_engine_zones.ml` so the **OCaml typechecker itself** rejects reading printed types/P/T/keywords/abilities on battlefield permanents — they can only read `Evaluated_characteristics.t`!
  - Even better, if we ever need structural lint checks across `lib/rules_engine/` (e.g., verifying zero card-name string comparisons or zero banned module opens), write them using OCaml's own parser/AST (`compiler-libs` / `ppxlib`) or module-interface boundaries rather than `ripgrep`/regex (which misses aliased bindings and hits comments).

#### 2. One Compositional `Object_filter.t` (replaces 47 `Target_spec` + 11 `Cr_layers.Filter` + ad-hoc trigger checks)
```ocaml
module Cmp : sig
  type t = Eq | Ne | Lt | Le | Gt | Ge
end

module Quantity : sig
  type t =
    | Const of int
    | X
    | Trigger_amount
    | Count_objects of Object_filter.t
    | Controller_life
    | Controller_hand_size
    | Controller_graveyard_size
    | Source_counters of Counter_kind.t
    | Target_power of Target_id.t
    | Target_mana_value of Target_id.t
    | Opponent_noncombat_damage_this_turn
    | Attacking_creature_count
end

and Object_filter : sig
  type t =
    | Any
    | Self
    | Attached_to_source
    | In_zone of Zone.t
    | Has_type of Card.Card_type.t
    | Has_subtype of Subtype.t
    | Has_basic_land_type of Basic_land_type.t
    | Has_color of Card.Color.t
    | Colorless
    | Monocolored
    | Legendary
    | Basic
    | Token
    | Historic
    | Controlled_by of Player_rel.t   (* You | Opponent | Owner | Affected_player *)
    | Owned_by of Player_rel.t
    | Tapped
    | Attacking
    | Dealt_damage_this_turn
    | Has_keyword of Cr_keyword.t
    | Power of Cmp.t * Quantity.t
    | Mana_value of Cmp.t * Quantity.t
    | And of t list
    | Or of t list
    | Not of t
end
```
- **One single evaluator** `Eval_filter.matches` evaluates `Object_filter.t` against `Evaluated_characteristics.t` (on battlefield) or zone-appropriate characteristics (on stack/graveyard/hand, including CDAs per `R16`).
- `Target_spec.t` (47 constructors) collapses to:
  ```ocaml
  module Target_slot : sig
    type t =
      | Player of Player_rel.t
      | Object of Object_filter.t        (* zone encoded in filter! *)
      | Damageable of { players : Player_rel.t option; objects : Object_filter.t option }
      | Spell_on_stack of Object_filter.t
      | Spell_or_ability_on_stack of { single_target_only : bool }
  end
  ```
- `Trigger_event.t` (72 constructors!) collapses to **~14 event kinds + `Object_filter.t`**:
  ```ocaml
  module Trigger_event : sig
    type t =
      | Enters_battlefield of Object_filter.t
      | Leaves_battlefield of Object_filter.t
      | Dies of Object_filter.t
      | Cast_spell of { caster : Player_rel.t; filter : Object_filter.t; nth_this_turn : int option; without_mana : bool }
      | Magecraft
      | Draw_card of { player : Player_rel.t; nth_this_turn : int option }
      | Life_change of { player : Player_rel.t; kind : [ `Gain | `Lose | `Pay ] }
      | Counter_added of Object_filter.t
      | Deals_damage of { source : Object_filter.t; target : [ `Any | `Player | `Opponent | `Creature ]; combat_only : bool; noncombat_only : bool; exact_amount : int option }
      | Attacks of { attacker : Object_filter.t; min_attackers : int option; first_time_this_turn : bool; defending : Player_rel.t option }
      | Step_begins of { step : [ `Upkeep | `Draw | `First_main | `Begin_combat | `End_step ]; whose : [ `Yours | `Each ] }
      | Untaps of Object_filter.t
      | Lose_control of Object_filter.t
      | Card_moves of { from_zone : Zone.t option; to_zone : Zone.t; filter : Object_filter.t }
      | Tapped_for_mana of Object_filter.t
  end
  ```

#### 3. Delete the 34 card-name string checks inside `cr_engine*.ml`
Replace every `String.equal ... name` gameplay check (`Khârn`, `Wedding Ring`, `Grasp of Fate`, `Grafted Wargear`, `Otawara`, `Umbral Mantle`, `Pilot`, `Nelly Borca`, `Sorin`, `The Great Work`, `Tandem Lookout`, `Ghyrson`, `Vivi`, `Struggle for Project Purity`, `Heliod`, `Wandering Fumarole`, `Forked Bolt`, `Jeska's Will`, `Construct`, `Approach`) with typed abilities/flags on `Card_def.t` / `Token_spec.t` / `Static_def.t`.

### Acceptance criteria
- **Typechecker-enforced boundary:** `Printed_characteristics.t` is abstract in `cr_types.mli`, so `cr_engine_combat.ml`, `cr_engine_effects.ml`, `cr_engine_targeting.ml`, and `cr_engine_zones.ml` cannot access printed types/P/T/keywords directly without going through `Evaluated_characteristics.t`.
- **Zero card-name dispatch in engine logic:** Verified via OCaml's AST/typedtree (or opaque `Card_name.t` — making card names a display-only opaque type inside engine logic so you literally *cannot* call `String.equal` on a card's name in gameplay modules!), leaving 0 card-name branches in `cr_engine*.ml`.
- `Target_spec.t` (47 constructors) and the 72-variant `Trigger_event.t` are deleted and replaced by `Object_filter.t` + ~14-variant `Trigger_event.t`.
- New Quickcheck/unit property: `Dress Down` / `Humility` / `Imprisoned in the Moon` / `Blood Moon` suppress all static/triggered/mana abilities uniformly across *every* registered card that uses `Object_filter`.

---

## Stage 4: Compositional Core `Effect` & `Static` AST + `Special` Quarantine (`persistent`)

**Plain-English goal:** Collapse the 192 one-off effects and 65 static abilities down to ~40 orthogonal Lego bricks that handle 85–90% of Magic cards cleanly (including Sparky compilation and wacky combos), while putting the genuinely weird ~10–15% into an explicitly quarantined `Special_effect.t` module instead of letting them pollute the core AST or `player_state`.

### Concrete OCaml changes

#### 1. Clean separation: `Core_effect.t` (Sparky target) vs. `Special_effect.t` (built-in quarantine)
```ocaml
module Core_effect : sig
  (* ~35-45 orthogonal primitives. Every constructor is legal for BOTH built-ins AND Sparky JSON IR! *)
  type t =
    | Nop
    | Sequence of t list
    | May of t
    | If of { cond : Condition.t; then_ : t; else_ : t }
    | Modal of { header : string; min_choices : int; max_choices : int; modes : (string * Targeted_body.t) list }
    | Draw of { who : Recipient.player; count : Quantity.t }
    | Discard of { who : Recipient.player; count : Quantity.t; filter : Object_filter.t option }
    | Mill of { who : Recipient.player; count : Quantity.t }
    | Scry of int
    | Surveil of int
    | Loot of { draw : int; discard : int }
    | Wheel of { who : Recipient.player; draw : int }
    | Gain_life of { who : Recipient.player; amount : Quantity.t }
    | Lose_life of { who : Recipient.player; amount : Quantity.t }
    | Deal_damage of { target : Recipient.damageable; amount : Quantity.t }
    | Deal_damage_each of { players : Player_rel.t option; objects : Object_filter.t option; amount : Quantity.t }
    | Move_object of { target : Target_id.t; to_zone : Zone.t; tapped : bool; cant_regenerate : bool; return_immediately : bool }
    | Move_matching of { filter : Object_filter.t; to_zone : Zone.t; cant_regenerate : bool }
    | Sacrifice_choice of { who : Recipient.player; filter : Object_filter.t; count : Quantity.t }
    | Counter_spell of { target : Target_id.t; unless_pay : Quantity.t option }
    | Create_token of { owner : Recipient.player; token : Token_spec.t; count : Quantity.t }
    | Search_library of { who : Recipient.player; filter : Object_filter.t; to_zone : Zone.t; to_top : bool; tapped : bool; count : int; reveal : bool; optional : bool }
    | Exile_impulse of { count : int; duration : Permission_duration.t; free_cast : bool }
    | Add_counters of { target : [ `Self | `Target of Target_id.t | `Matching of Object_filter.t ]; kind : Counter_kind.t; count : Quantity.t }
    | Tap_or_untap of { target : [ `Self | `Target of Target_id.t | `Matching of Object_filter.t ]; action : [ `Tap | `Untap ]; up_to : int option }
    | Apply_continuous of { filter : Object_filter.t; mods : Cr_layers.Modification.t list; duration : Duration.t }
    | Change_control of { target : Target_id.t; new_controller : Recipient.player; duration : Duration.t }
    | Attach_self of { target : Target_id.t }
    | Add_mana of { symbol : Mana_symbol.t; amount : Quantity.t; persistent_until_eot : bool }
    | Additional_land_drops of { count : int; duration : Duration.t }
    | Prevent_damage of { scope : [ `All_combat | `From_object of Target_id.t ]; duration : Duration.t }
    | Schedule_delayed_trigger of Delayed_trigger_spec.t
    | Extra_turn of Recipient.player
    | Extra_combat
    | Win_game of Recipient.player
    (* ...small set of genuinely reusable keyword actions like Crew, Suspect, Goad, Phase_out, Transform *)
end

module Effect : sig
  type t =
    | Core of Core_effect.t
    | Special of Special_effect.t  (* Quarantine for truly one-off cards: Approach, Gifts, Chaos_warp, Reins_of_power, etc. *)
end
```
- **Instant payoff in `cr_card_validator.ml`:** The 120-line hardcoded forbidden-effect blacklist (`cr_card_validator.ml:310-429`) disappears completely — `card_compiler_ir.ml` only constructs `Core_effect.t`!
- **Instant payoff in `Static_def.t`:** Add `Continuous_grant of { cond : Condition.t; filter : Object_filter.t; mods : Cr_layers.Modification.t list }` and `Cost_modifier of { filter : Object_filter.t; delta : Quantity.t; applies_to : Player_rel.t }` and `Replacement of Replacement_spec.t`. That immediately replaces ~35 bespoke `Static_def` variants (including `Darksteel_mutation_aura`, `Imprisoned_in_the_moon_aura`, `Blood_moon`, `Urborg`, `Humility`, `Dress_down`, `Deaths_shadow_pt`, `Master_of_etherium`, `Psychosis_crawler`, `Storm_kiln_artist`, `Waker_of_waves`, `Razorkin`, `Sokrates`, `Lord_buff`, `Equipment_bonus`, `Attached_modify_pt`) — and unlocks Sparky to compile almost any Aura, Equipment, Lord, or Layer-modifying card cleanly!
- **Clean up `player_state` & `Cr_object.t`:** Replace card-specific mutable fields (`bauble_draws`, `denial_draws`, `locust_returns`, `exiled_playable_by`, `emry_castable_artifacts`, `great_work_access`, `chosen_label = Some "Urza"`, `persistent_r`) with generic tables on `Cr_engine_state.t`:
  - `delayed_triggers : Delayed_trigger.t list`
  - `play_permissions : Play_permission.t list` (with typed `Permission_duration.t`: `Until_end_of_turn | Until_end_of_next_turn | While_in_zone`)
  - `mana_pool` tagged with optional retention duration instead of `mutable persistent_r`.

### Acceptance criteria
- `Core_effect.t` has ≤ 45 constructors; `Special_effect.t` contains only genuinely irreducible one-offs (target ≤ 25) and is unreachable from `card_compiler_ir.ml`.
- All 506 built-ins migrated, `registered_families.exe` updated to report core vs. special breakdown, and Sparky's `card_compiler_ir.ml` + system prompt updated to target `Core_effect.t` + `Continuous_grant` directly (`schema_version` bumped).
- All 85+ rules tests, pod tests, table_server tests, and replays pass.

---

## Stage 5: Transactional Rollback, Defunctionalized Continuations & Quickcheck Laws (`high` → `persistent`)

**Plain-English goal:** Make it impossible for an illegal move to leave the game half-mutated (CR 734.1), replace fragile in-memory pause functions with inspectable data frames, and unleash `Core_quickcheck` + shrinking to hammer real Magic rules laws across randomly generated Lego-brick cards.

### Concrete changes
1. **Transactional `apply_action` (CR 734.1):**
   - Snapshot-or-validate cleanly at the `apply_action` boundary so *any* `Error _` return is guaranteed to leave the game state (aside from `illegal_actions_rejected` / rejection event) bit-identical.
2. **Defunctionalize `Resume_choice` (`int list -> unit`) into explicit `Step_frame.t list`:**
   - Now that Stage 4 collapsed 192 effects into ~40 core bricks, replace the remaining `after_choice` closure chains with a small, serializable continuation stack (`Resolve_sequence`, `Collect_player_choices`, `Order_graveyard`, `Choose_mode`, `Choose_replacement`, `Finish_resolution`).
   - Enables direct mid-choice state inspection and cleaner reconnect/restore without replaying from turn 1.
3. **Algebraic Quickcheck Laws in `test/rules/cr_quickcheck_test.ml`:**
   - Generate random valid `Core_effect.t` + `Cast_plan.t` + `Continuous_grant` cards using `Core_quickcheck` with shrinking, and assert universal CR laws:
     - **Law 1 (CR 734.1):** Rejecting any illegal action at any prompt leaves full state hash bit-identical.
     - **Law 2 (CR 118.8–118.9):** Alternative costs never stack with each other; additional costs always compose with alternative costs; `{X}` is consistent across cost and effect.
     - **Law 3 (CR 613):** Under `Dress Down` / `Humility`, no creature retains printed/static layer-6 abilities; under `Imprisoned in the Moon`, a planeswalker cannot be attacked or lose loyalty.
     - **Law 4 (Hidden info):** Permuting hidden cards (library/opponent hand) never changes public views or prompt timing.
     - **Law 5 (R43 loop progress):** Fix the remaining P0 finite-countdown false-draw bug and verify bounded vs. unbounded loops.

---

## Orchestration & Review Protocol (Neon + Astra)

For every stage:
1. **Neon** creates/updates the working branch (`refactor/rules-ast-redesign` off `main` at `533207f`) and dispatches one **Astra** subtask (`codex` / `gpt-6.3-astra`) with:
   - The exact stage scope, non-negotiable type invariants, and explicit permission to delete legacy internal types.
   - Effort: **`high`** for Stage 1 (and any focused P0 follow-up); **`persistent`** for Stages 2, 3, 4, and 5's continuation migration.
   - **Mandatory Step-0 Pushback Rule:** *"Before writing code, check the proposed types against the actual callers (`cr_mana`, `cr_layers`, `card_compiler_ir`, `rules_session`). If any proposed type creates awkward friction, simplify the type rather than hacking around the spec, and note why."*
   - **Mandatory Verification Gate:** `opam exec --switch=oxcaml -- dune runtest`, `./scripts/verify.sh --fmt-changed`, seed-42 replay verification, and `pod eval`.
2. **Neon** wakes up when Astra finishes, audits the actual git diff against the stage's type invariants (checking for leaked string checks, backwards-compat bloat, or weakened tests), fixes small nits or sends a tight follow-up if needed, and only then dispatches the next stage.

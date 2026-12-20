# IT'S A CIRCUS OF VALUE

The [Myra the Magnificent list](../decks/examples/circus_of_value.txt) follows [Archidekt 29165419](https://archidekt.com/decks/29165419). The starting deck has one commander and 99 mainboard cards. Two sections follow the mainboard.

* `Attractions:` contains 22 singleton cards. The [printing data](../data/preset_attractions.json) pins each Scryfall ID, collector number, Visit text and set of lit numbers. A name-only lookup can return a different set of lights. The offline bundle and engine therefore use the same pinned printings.
* `Sideboard:` contains 23 cards for Burning Wish and Cunning Wish. In a Rules-Enforced lobby, a Wish in the starting deck enables this section. Local `pod sim` and `pod serve` use the explicit `-allow-wishboard` option. Without opt-in, rules imports still reject sideboards. Maybeboards, considering lists and outside-game companions remain excluded even with opt-in.

The Refine workbench preserves both sections when editing the mainboard and includes them in rules coverage. The bracket calculation still uses the starting hundred.

Use the [local four-game example](../README.md) to check the deck against the playgroup. The engine shuffles the Attraction deck separately, records the raw dice and final roll, and verifies the resulting journal using `pod replay <file> -verify`.

## At the table

An open Attraction displays its lights and any cards linked by midway counters. The first main phase rolls before priority if the active player controls an Attraction. Matched Visits, linked abilities and roll triggers enter the same trigger-order prompt. The player details panel shows the last visit, remaining deck and Junkyard, tickets, Ring level and restricted mana.

Wishboard names appear only to the owner until a Wish reveals a card. Foretell and Suspend are hand actions. The owner can see a foretold card in exile while other players see a face-down card. Suspended cards display their time counters. The cast of a copy goes through the normal choices for modes, targets and additional costs. The corresponding exiled card stays in exile.

## Coverage and compatibility

The registry adds 38 starting-deck definitions, 22 Attractions and 22 Wish targets. Across all 145 physical cards the [scenario suite](../test/rules/circus_test.ml) asserts 143 Full, two Partial and zero Fallback. Both Partial entries use the reason `Sticker placement requires Unfinity sticker sheets (not modeled)`. This affects Costume Shop and the fourth mode of Command Performance. Opening an Attraction, rolling to visit and gaining two tickets are implemented.

The compiler accepts the reusable instructions through [card_compiler_ir.ml](../lib/table_server/card_compiler_ir.ml). Use the [current overlay schema](../README.md#quick-start) when recompiling. Binary seat clients use `commander.join_seat` version 6. The three new event constructors are appended after all existing journal tags. The [session tests](../test/table_server/circus_session_test.ml) cover offline admission, pinned images, private choices and replay.

## Constructor changes from `a35ec86`

These counts compare OCaml type declarations before PPX expansion. The first table counts top-level constructors only. The one new built-in-only effect is `Tunnel_of_love`. Its opponent and controller choose creatures in sequence and then the controller decides between simultaneous exile with a delayed return and a fight. The choices and follow-up steps are serialized as data. The portable compiler cannot construct this effect.

| Variant | Before | After | Added | Removed |
| --- | ---: | ---: | --- | --- |
| `Trigger_event.t` | 15 | 15 | `Player_action` | `Library_action` |
| `Core_effect.t` | 45 | 45 | `Choose_in_turn`, `Counters`, `Player_rule` | `Add_counters`, `Add_player_counters`, `Set_max_hand_size` |
| `Special_effect.t` | 21 | 22 | `Tunnel_of_love` | — |
| `Effect.t` | 2 | 2 | — | — |
| `Special_static.t` | 7 | 7 | — | — |
| `Static_def.t` | 25 | 25 | — | — |
| `Alt_cost.t` | 8 | 10 | `Suspend`, `Foretell` | — |
| `Additional_cost.t` | 6 | 7 | `Discard_card` | — |

### Other named variants

The following declarations come from `Cr_card_dsl`, `Cr_types`, `Cr_layers` and `Cr_mana`. `Quantity.t` re-exports `Object_filter.quantity`. The two rows describe the same constructors.

| Variant | Before | After | Added | Removed |
| --- | ---: | ---: | --- | --- |
| `Trigger_event.damage_pattern` | 3 | 4 | `To_player_from_group` | — |
| `Recipient.objects` | 5 | 6 | `Previous_permanents` | — |
| `Movement.t` | 10 | 14 | `Linked`, `Open_attraction`, `Exile_top`, `Random_card` | — |
| `Core_effect.delayed_event` | 5 | 7 | `Linked_step`, `Visit_chosen` | — |
| `Core_effect.condition` | 10 | 11 | `Cast_outside_hand` | — |
| `Trigger_condition.t` | 19 | 20 | `Enabled` | — |
| `Static_def.entry` | 6 | 7 | `Roll_base_pt` | — |
| `Core_effect.counter_subject` | 0 | 3 | `On_permanents`, `On_player`, `On_source` | — |
| `Zone.t` | 8 | 11 | `Attraction_deck`, `Junkyard`, `Wishboard` | — |
| `Subtype.t` | 19 | 21 | `Attraction`, `Class` | — |
| `Cr_keyword.t` | 32 | 34 | `Horsemanship`, `Protection_from_creature_type` | — |
| `Object_filter.t` | 36 | 38 | `Phased_by_source`, `Has_counter` | — |
| `Object_filter.quantity` | 42 | 46 | `Source_level`, `Visits_this_turn`, `Least_toughness`, `Previous_max_count` | — |
| `Quantity.t` | 42 | 46 | `Source_level`, `Visits_this_turn`, `Least_toughness`, `Previous_max_count` | — |
| `Duration.t` | 4 | 5 | `Until_end_of_turn_or_roll` | — |
| `Granted_ability.t` | 10 | 12 | `Tap_for_spells`, `Must_be_blocked` | — |
| `Static_mod.t` | 17 | 19 | `Add_legendary`, `Set_base_stat` | — |
| `Modification.t` | 21 | 24 | `Copy_face`, `Add_legendary`, `Set_base_stat` | — |
| `direct_output` | 4 | 5 | `Spell_only` | — |

### Polymorphic variant tags

Each row counts tags in the indicated declaration or constructor payload. Tags are listed without their leading backtick. `Player_action` retains the old library actions and adds two roll events. Counter updates and player rules now share the `Counters` and `Player_rule` instructions. Payload changes, such as the quantity accepted by `Exile_impulse`, do not add constructors.

| Variant | Before | After | Added | Removed |
| --- | ---: | ---: | --- | --- |
| `Trigger_event.t.Cast_spell` | 6 | 7 | `Earlier_instants_sorceries` | — |
| `Trigger_event.t.Object_action` | 2 | 3 | `Visit` | — |
| `Trigger_event.t.Library_action` | 3 | 0 | — | `Scry`, `Surveil`, `Either` |
| `Core_effect.t.Choose_cards` | 9 | 10 | `Wishboard` | — |
| `Core_effect.t.Create_token` | 2 | 3 | `Legendary` | — |
| `Core_effect.t.Create_copy` | 2 | 3 | `Onto_others` | — |
| `Core_effect.t.Add_player_counters` | 2 | 0 | — | `Experience`, `Rad` |
| `Core_effect.t.Set_status` | 6 | 8 | `Gain_level`, `Phase_until_visit` | — |
| `Core_effect.t.Extra` | 3 | 4 | `After_first_combat` | — |
| `Core_effect.t.Randomize` | 3 | 5 | `Visit`, `Next_ignore` | — |
| `Core_effect.t.Cast_now` | 2 | 7 | `Hand_sharing_type`, `Source_in_exile`, `Copies_of_previous`, `Copies_of_linked`, `Last_exiled` | — |
| `Effect.requirement.Event_subject` | 4 | 5 | `Cards` | — |
| `Static_def.t.Replace` | 2 | 5 | `Ignore_lowest`, `Reroll`, `Exchange_base_pt` | — |
| `Trigger_event.t.Player_action` | 0 | 5 | `Scry`, `Surveil`, `Either`, `Roll`, `Roll_to_visit` | — |
| `Movement.t.Linked` | 0 | 4 | `Exile`, `Return`, `Bottom`, `Sacrifice` | — |
| `Movement.t.Exile_top` | 0 | 2 | `Count`, `Until` | — |
| `Movement.t.Random_card` | 0 | 2 | `Discard`, `Graveyard_to_hand` | — |
| `Core_effect.delayed_event.Linked_step` | 0 | 3 | `Previous`, `Previous_if_present`, `Event` | — |
| `Core_effect.counter_subject.On_player` | 0 | 3 | `Experience`, `Rad`, `Ticket` | — |
| `Core_effect.t.Player_rule` | 0 | 2 | `Max_hand_size`, `Ring_tempts` | — |
| `Core_effect.t.Redirect` | 0 | 2 | `Single`, `Any` | — |
| `Target_spec.chosen` | 2 | 3 | `Stack_item` | — |
| `Static_mod.t.Set_base_stat` | 0 | 2 | `Power`, `Toughness` | — |
| `Modification.t.Set_base_stat` | 0 | 2 | `Power`, `Toughness` | — |
| `Mana_mode.t.Conditional` | 3 | 4 | `Spell` | — |

### Engine continuations and wire variants

The internal rows come from `Cr_engine_state`. `Legal_choice` belongs to the seat action protocol, `Rules_legal_choice` to the table server and `Payload` to the event journal.

| Variant | Before | After | Added | Removed |
| --- | ---: | ---: | --- | --- |
| `internal_action` | 4 | 5 | `Int_exile_from_hand` | — |
| `trigger_subject` | 4 | 5 | `Event_cards` | — |
| `Play_permission.mode` | 3 | 4 | `Foretold` | — |
| `Stack_frame.choice` | 15 | 17 | `Independent_target`, `Choose_copy_to_cast` | — |
| `Stack_frame.step` | 6 | 7 | `Offer_copies` | — |
| `Zone_frame.choice` | 18 | 22 | `Roll_order`, `Ignore_roll`, `Reroll`, `Exchange_roll` | — |
| `Effect_frame.selection` | 9 | 10 | `Wishboard` | — |
| `Effect_frame.choice` | 36 | 44 | `Designate_bearer`, `Choose_branch`, `Choose_opponent`, `Opposing_creature`, `Your_creature`, `Exile_or_fight`, `Bottom_linked`, `Link_permanent` | — |
| `Effect_frame.step` | 18 | 21 | `Next_chooser`, `Return_at_end_step`, `Refresh_card`, `Record_cards` | `Record_mill` |
| `internal_action.Int_exile_from_hand` | 0 | 2 | `Suspend`, `Foretell` | — |
| `Zone_frame.roll_purpose` | 0 | 3 | `Effect_result`, `Visit`, `Entering` | — |
| `Zone_frame.choice.Exchange_roll` | 0 | 2 | `Power`, `Toughness` | — |
| `Legal_choice.t` | 3 | 4 | `Special_action` | — |
| `Legal_choice.t.Special_action` | 0 | 2 | `Foretell`, `Suspend` | — |
| `Rules_legal_choice.kind` | 3 | 4 | `Special_action` | — |
| `Rules_legal_choice.kind.Special_action` | 0 | 2 | `Foretell`, `Suspend` | — |
| `Payload.t` | 25 | 28 | `Dice_rolled`, `Card_foretold`, `Card_suspended` | — |

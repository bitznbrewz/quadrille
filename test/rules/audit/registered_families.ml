(* Read-only index of the built-in definitions. A row identifies a caller to exercise, not
   a claim about its rules text or engine support. *)
open Core
open Quadrille_rules
open Cr_types
module D = Cr_card_dsl

(* Take the tag only at a known variant boundary. Fields, arbitrary strings and nested
   values in the payload must never become constructor names. *)
let tag sexp_of value =
  match sexp_of value with
  | Sexp.Atom name | List (Atom name :: _) -> name
  | other -> failwith ("Expected variant: " ^ Sexp.to_string other)
;;

let child path index = sprintf "%s[%d]" path index

let index (def : D.Card_def.t) =
  let row ?(target = "-") path family constructor =
    printf "%s\t%s\t%s\t%s\t%s\n" family constructor def.name path target
  in
  let mana path (cost : Cr_mana_cost.t) =
    let flag present kind = if present then row path "cost" kind in
    flag (cost.generic > 0) "generic";
    flag (cost.colorless > 0) "colorless";
    flag (not (List.is_empty cost.colored)) "colored";
    flag (not (List.is_empty cost.hybrid)) "hybrid";
    flag (not (List.is_empty cost.phyrexian)) "phyrexian";
    flag (cost.x_count > 0) "x"
  in
  let player path relation = row path "player" (tag Player_rel.sexp_of_t relation) in
  let rec filter path (f : Object_filter.t) =
    row path "filter" (tag Object_filter.sexp_of_t f);
    match f with
    | And children | Or children -> List.iteri children ~f:(fun i -> filter (child path i))
    | Not f -> filter (path ^ ".not") f
    | Controlled_by who | Owned_by who -> player path who
    | Power (cmp, quantity) | Mana_value (cmp, quantity) ->
      row path "comparison" (tag Cmp.sexp_of_t cmp);
      row path "quantity" (tag Quantity.sexp_of_t quantity);
      (match quantity with
       | Count_objects f -> filter (path ^ ".count") f
       | Const _ | X | Trigger_amount | Controller_life | Controller_hand_size
       | Controller_graveyard_size | Source_counters _ | Opponent_noncombat_damage_this_turn
       | Attacking_creature_count -> ())
    | Any | Self | Attached_to_source | Paired_with_source | In_zone _ | Has_type _
    | Has_subtype _ | Has_basic_land_type _ | Has_color _ | Colorless | Monocolored
    | Legendary | Basic | Token | Historic | Planeswalker | Permanent | Tapped | Attacking
    | Dealt_damage_this_turn | Has_keyword _ | Specific _ | Resolved_group _ -> ()
  in
  let target_tag path spec =
    let domain = tag Target_spec.sexp_of_t spec in
    let path = path ^ ".target" in
    (match spec with
     | `No_target | `Single_target_stack_item -> ()
     | `Player rel -> player path rel
     | `Damageable (rel, f) -> player path rel; filter path f
     | `Spell_or_permanent (spell, permanent) ->
       filter (path ^ ".spell") spell;
       filter (path ^ ".permanent") permanent
     | `Creature f | `Permanent f | `Damageable_permanent f | `Spell f
     | `Own_gy_card f | `Own_gy_permanent f | `Gy_card f | `Gy_permanent f -> filter path f);
    domain
  in
  let event path (event : D.Trigger_event.t) =
    row path "event" (tag D.Trigger_event.sexp_of_t event);
    let path = path ^ ".event" in
    match event with
    | Enters_battlefield { controller; filter = f; _ }
    | Cast_spell { caster = controller; filter = f; _ }
    | Graveyard_move (_, controller, f) -> player path controller; filter path f
    | Leaves_battlefield f | Dies f | Counter_added f | Untaps f | Lose_control f
    | Tapped_for_mana f -> filter path f
    | Draw_card (rel, _) | Life_change (rel, _) | Step_begins (_, rel) | Final_chapter rel ->
      player path rel
    | Deals_damage { pattern; _ } ->
      row path "damage_pattern" (tag D.Trigger_event.sexp_of_damage_pattern pattern);
      (match pattern with
       | To_creature f -> filter (path ^ ".target") f
       | From_source (source, target) ->
         filter (path ^ ".source") source;
         row path "damage_target" (tag D.Trigger_event.sexp_of_damage_target target);
         (match target with
          | Any_recipient -> ()
          | Creature f -> filter (path ^ ".target") f
          | Player rel | Affected rel -> player (path ^ ".target") rel))
    | Attacks { attacker; player = who; defending; _ } ->
      player path who;
      Option.iter attacker ~f:(filter (path ^ ".attacker"));
      Option.iter defending ~f:(player (path ^ ".defending"))
  in
  let rec visit_effect path (eff : D.Effect.t) =
    let target = target_tag path (D.Effect.target eff) in
    row ~target path "effect" (tag D.Effect.sexp_of_t eff);
    match eff with
    | Create_tokens { token; _ } | Create_x_tokens token
    | Destroy_target_and_give_token (_, token) | Exile_target_and_give_token (_, token)
    | Counter_target_spell { give_tokens = Some (token, _); _ } ->
      List.iter token.abilities ~f:(fun ability ->
        row path "token_ability" (tag Token_ability.sexp_of_t ability))
    | May e -> visit_effect (path ^ ".may") e
    | Up_to_one_target e -> visit_effect (path ^ ".up_to_one") e
    | Sequence es ->
      List.iteri es ~f:(fun i -> visit_effect (child (path ^ ".sequence") i))
    | Modal { modes; _ } ->
      List.iteri modes ~f:(fun i (_, e) -> visit_effect (child (path ^ ".mode") i) e)
    | _ -> ()
  in
  let spell path = function
    | D.Spell.Resolve Nop -> ()
    | Resolve body -> visit_effect path body
    | Permanent_aura { enchant } ->
      row path "enchant" (target_tag path (enchant :> Target_spec.t))
  in
  row "card" "coverage" (tag D.Coverage_tier.sexp_of_t def.coverage);
  spell "spell" def.spell;
  Option.iter def.mana_cost_override ~f:(mana "override");
  List.iteri def.alt_costs ~f:(fun i alt ->
    let path = child "alternative" i in
    row path "alternative" (tag D.Alt_cost.sexp_of_t alt);
    mana path (D.Alt_cost.mana alt);
    match alt with
    | Overload { body; _ } -> visit_effect path (D.Untargeted_effect.body body)
    | Flashback _ | Disguise _ | Warp _ | Free_if_commander
    | Without_paying_mana_cost | Bolas_citadel_life -> ());
  List.iteri def.additional_costs ~f:(fun i cost ->
    let path = child "additional" i in
    row path "additional" (tag D.Additional_cost.sexp_of_t cost);
    match cost with
    | Offspring cost -> mana path cost
    | Pay_life_or_discard _ | Pay_x_life | Retrace_discard_land -> ());
  Option.iter def.cycling ~f:(mana "cycling");
  Option.iter def.channel ~f:(fun (cost, body) ->
    mana "channel" cost;
    visit_effect "channel" body);
  List.iteri def.triggers ~f:(fun i trigger ->
    let path = child "trigger" i in
    event path trigger.event;
    row path "condition" (tag D.Trigger_condition.sexp_of_t trigger.condition);
    Option.iter trigger.optional_payment ~f:(fun payment ->
      row path "payment" (tag D.Trigger_payment.sexp_of_t payment));
    visit_effect path trigger.body);
  let activation prefix i (ability : D.Activated_ability_def.t) =
    let path = child prefix i in
    let c = ability.cost in
    let cost present name = if present then row path "cost" name in
    mana path c.mana;
    cost c.tap_self "tap_self";
    cost c.sacrifice_self "sacrifice_self";
    cost (c.sacrifice_artifacts > 0) "sacrifice_artifacts";
    cost (c.sacrifice_nonlands > 0) "sacrifice_nonlands";
    cost (c.sacrifice_creatures > 0) "sacrifice_creatures";
    cost (c.pay_life > 0) "pay_life";
    cost c.pay_commander_colors_life "pay_commander_colors_life";
    cost c.discard_card "discard_card";
    cost (c.exile_gy_cards > 0) "exile_gy_cards";
    cost (Option.is_some c.remove_counters) "remove_counters";
    cost (Option.is_some c.sacrifice_token_named) "sacrifice_token_named";
    Option.iter c.sacrifice_matching ~f:(fun f ->
      cost true "sacrifice_matching";
      filter (path ^ ".sacrifice") f);
    visit_effect path ability.body
  in
  List.iteri def.activated ~f:(activation "activation");
  List.iter def.statics ~f:(fun s ->
    row "card" "static" (tag D.Static_def.sexp_of_t s);
    match s with
    | Channel_reduction f -> filter "card.channel_reduction" f
    | Saga_chapters chapters ->
      List.iteri chapters ~f:(fun i -> visit_effect (child "card.chapter" i))
    | _ -> ());
  List.iter def.mana_abilities ~f:(fun m ->
    row "card" "mana" (tag D.Mana_ability_spec.sexp_of_t m));
  List.iter def.extra_keywords ~f:(fun k ->
    row "card" "keyword" (tag Cr_keyword.sexp_of_t k));
  let entry path etb = row path "entry" (tag D.Land_etb_condition.sexp_of_t etb) in
  if not (D.Land_etb_condition.equal def.land_etb Always_untapped)
  then entry "card" def.land_etb;
  match def.faces with
  | Single -> ()
  | faces ->
    row "back" "face" (tag D.Face_def.sexp_of_t faces);
    (match faces with
     | Single -> ()
     | Modal_land side -> entry "back" side.etb
     | Disguisable { turn_up_cost; when_turned_up } ->
       mana "disguise" D.Face_def.disguise_cost;
       mana "turn_up" turn_up_cost;
       Option.iter when_turned_up ~f:(fun (_, body) -> visit_effect "turned_up" body)
     | Split { other = side; _ } | Modal_spell side ->
       mana "back" side.mana_cost;
       spell "back" side.spell;
       List.iter side.extra_keywords ~f:(fun k ->
         row "back" "keyword" (tag Cr_keyword.sexp_of_t k));
       List.iteri side.activated ~f:(activation "back.activation"))
;;

let () =
  printf "family\tconstructor\tname\tpath\ttarget\n";
  List.iter (D.registered_card_names ()) ~f:(fun name ->
    index (D.lookup_by_name name |> Option.value_exn ~message:name))
;;

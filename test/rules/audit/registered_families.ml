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
  let target_tag = tag Target_spec.sexp_of_t in
  let rec visit_effect path target (eff : D.Effect.t) =
    row ~target path "effect" (tag D.Effect.sexp_of_t eff);
    match eff with
    | May e -> visit_effect (path ^ ".may") target e
    | Sequence es ->
      List.iteri es ~f:(fun i -> visit_effect (child (path ^ ".sequence") i) target)
    | Modal { modes; _ } ->
      List.iteri modes ~f:(fun i (_, mode_target, e) ->
        visit_effect (child (path ^ ".mode") i) (target_tag mode_target) e)
    | _ -> ()
  in
  row "card" "coverage" (tag D.Coverage_tier.sexp_of_t def.coverage);
  if not (D.Effect.equal def.spell_effect Nop)
  then visit_effect "spell" (target_tag def.spell_target) def.spell_effect;
  Option.iter def.mana_cost_override ~f:(mana "override");
  if def.free_if_commander then row "spell" "cost" "free_if_commander";
  if def.additional_pay_x_life then row "spell" "cost" "additional_pay_x_life";
  if Option.is_some def.additional_life_or_discard
  then row "spell" "cost" "additional_life_or_discard";
  Option.iter def.flashback ~f:(mana "flashback");
  Option.iter def.cycling ~f:(mana "cycling");
  Option.iter def.channel ~f:(fun (cost, target, eff) ->
    mana "channel" cost;
    visit_effect "channel" (target_tag target) eff);
  Option.iter def.overload ~f:(fun (cost, eff) ->
    mana "overload" cost;
    visit_effect "overload" "-" eff);
  Option.iter def.aura_target ~f:(fun target -> row "aura" "target" (target_tag target));
  List.iteri def.triggers ~f:(fun i trigger ->
    let path = child "trigger" i in
    row path "event" (tag D.Trigger_event.sexp_of_t trigger.event);
    row path "condition" (tag D.Trigger_condition.sexp_of_t trigger.condition);
    Option.iter trigger.optional_payment ~f:(fun payment ->
      row path "payment" (tag D.Trigger_payment.sexp_of_t payment));
    visit_effect path (target_tag trigger.target) trigger.eff);
  List.iteri def.activated ~f:(fun i ability ->
    let path = child "activation" i in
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
    visit_effect path (target_tag ability.target) ability.eff);
  List.iter def.statics ~f:(fun s -> row "card" "static" (tag D.Static_def.sexp_of_t s));
  List.iter def.mana_abilities ~f:(fun m ->
    row "card" "mana" (tag D.Mana_ability_spec.sexp_of_t m));
  List.iter def.extra_keywords ~f:(fun k ->
    row "card" "keyword" (tag Cr_keyword.sexp_of_t k));
  let entry path etb = row path "entry" (tag D.Land_etb_condition.sexp_of_t etb) in
  if not (D.Land_etb_condition.equal def.land_etb Always_untapped)
  then entry "card" def.land_etb;
  Option.iter def.mdfc_land ~f:(fun side -> entry "back" side.etb)
;;

let () =
  printf "family\tconstructor\tname\tpath\ttarget\n";
  List.iter (D.registered_card_names ()) ~f:(fun name ->
    index (D.lookup_by_name name |> Option.value_exn ~message:name))
;;

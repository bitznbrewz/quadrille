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
  let rec visit_effect path (eff : D.Effect.t) =
    let target = target_tag (D.Effect.target eff) in
    row ~target path "effect" (tag D.Effect.sexp_of_t eff);
    match eff with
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
      row path "enchant" (target_tag (enchant :> Target_spec.t))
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
    row path "event" (tag D.Trigger_event.sexp_of_t trigger.event);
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
    visit_effect path ability.body
  in
  List.iteri def.activated ~f:(activation "activation");
  List.iter def.statics ~f:(fun s -> row "card" "static" (tag D.Static_def.sexp_of_t s));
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

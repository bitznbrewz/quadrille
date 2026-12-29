open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
module Dsl = Cr_card_dsl

(* ========================================================================= *)
(* Cost Computation & Target Enumeration *)
(* ========================================================================= *)

(* CR 601.2. Self modifiers apply on the prospective spell. Other
   grants are relative to each active source's controller. In both cases
   test the selected face, including its CDA and printed colors. *)
let is_spell_rule = function
  | Dsl.Static_def.Cost_modifier _ | Grant_cast_keyword _ -> true
  | _ -> false
;;

let is_grant_cast_keyword = function
  | Dsl.Static_def.Grant_cast_keyword _ -> true
  | _ -> false
;;

let iter_spell_rules t ~eval seat ~from_zone (spell, ev) ~f =
  let apply ~self (ctx : Eval_filter.context) (rule : Dsl.Static_def.t) =
    match rule with
    | Cost_modifier { filter; applies_to; _ }
    | Grant_cast_keyword { filter; applies_to; _ }
      when Bool.equal self (Eval_filter.self_only filter) && Eval_filter.player ctx applies_to seat ->
      let ctx = Eval_filter.when_casting ctx ~from_zone ~owner:spell.Cr_object.owner in
      if Eval_filter.matches ctx filter spell ev then f ctx rule
    | _ -> ()
  in
  let self_statics = (active_rules t ev).statics in
  if List.exists self_statics ~f:is_spell_rule
  then (
    let ctx = filter_context ~source:spell t ~eval ~controller:seat in
    List.iter self_statics ~f:(apply ~self:true ctx));
  if has_spell_rule t ~eval
  then iter_statics ~matches_static:is_spell_rule t ~eval ~f:(apply ~self:false)
;;

let iter_cast_rules t ~eval seat (obj : Cr_object.t) face ~f =
  iter_spell_rules t ~eval seat ~from_zone:obj.zone (proposed_spell t ~controller:seat obj face) ~f
;;

(* CR 601.2i. Use the announced spell's mana value (including X) and actual
   origin even after it has moved onto the stack. Each instance triggers separately. *)
let cast_keywords t seat (plan : Dsl.Cast_plan.t) =
  let eval = evaluate_battlefield t in
  let spell, ev = spell_characteristics t ~controller:seat plan in
  let keywords = ref (active_rules t ev).extra_keywords in
  iter_spell_rules t ~eval seat ~from_zone:plan.from_zone (spell, ev) ~f:(fun _ -> function
    | Grant_cast_keyword { keyword; _ } ->
      (match keyword with
       | `Storm -> keywords := Cr_keyword.Storm :: !keywords
       | `Cascade zone ->
         if Option.for_all zone ~f:(Zone.equal plan.from_zone)
         then keywords := Cascade :: !keywords
       | `Casualty n -> keywords := Casualty n :: !keywords
       | `Improvise | `Flash | `Affinity -> ())
    | _ -> ());
  !keywords
;;

let granted_keyword t ~eval seat obj (face : Dsl.Face_def.selected) wanted =
  if List.mem (player t seat).next_cast_keywords wanted ~equal:Poly.equal
  then true
  else if (not (has_grant_cast_keyword t ~eval))
          && not (List.exists (lookup_def t face.oracle).statics ~f:is_grant_cast_keyword)
  then false
  else (
    let found = ref false in
    iter_cast_rules t ~eval seat obj face ~f:(fun _ -> function
      | Grant_cast_keyword { keyword; _ } when Poly.equal (wanted :> [ `Flash | `Affinity | `Improvise | `Storm | `Cascade of Zone.t option | `Casualty of int ]) keyword -> found := true
      | _ -> ());
    !found)
;;

type spell_cost =
  { mana : Cr_mana_cost.t
  ; life_payments : int list
  ; reduction : int
  }

let cost_for_face t seat (obj : Cr_object.t) ~from_zone
    ~(face : Dsl.Face_def.selected) ~alt_cost ~(additional_costs : Dsl.Additional_cost.t list) =
  let from_command_zone = Zone.equal from_zone Command in
  let eval = evaluate_battlefield t in
  let def = lookup_def t face.oracle in
  let is_liesa_life_tax =
    from_command_zone
    && List.mem
         def.statics
         (Dsl.Static_def.Special Liesa_commander_life_tax)
         ~equal:Dsl.Static_def.equal
  in
  let cmd_tax_mana =
    if from_command_zone && not is_liesa_life_tax
    then (casts_from_command (player t seat) obj.id) * 2
    else 0
  in
  (* CR 119.4, 903.8. Liesa requires a separate two-life payment
     for every earlier cast, although affordability uses their sum. *)
  let life_payments =
    if is_liesa_life_tax then List.init (casts_from_command (player t seat) obj.id) ~f:(fun _ -> 2)
    else []
  in
  (* Spell colors come from the printed cost regardless of the chosen alternative. *)
  let printed = face.printed in
  let raw_cost =
    let base = Option.value_map alt_cost ~default:printed ~f:Dsl.Alt_cost.mana in
    List.fold additional_costs ~init:base ~f:(fun cost -> function
      | Offspring extra | Kicker extra -> Cr_mana_cost.add cost extra
      | Pay_life_or_discard _
      | Pay_x_life
      | Sacrifice_for_reduction _
      | Discard_card
      | Retrace_discard_land -> cost)
  in
  let tax = ref cmd_tax_mana in
  let reduction = ref 0 in
  let own_artifacts = lazy (
    Map.count eval ~f:(fun ev ->
      Seat.equal ev.controller seat && Evaluated_characteristics.is_artifact ev))
  in
  if List.mem def.extra_keywords Affinity_for_artifacts ~equal:Cr_keyword.equal
  then reduction := Lazy.force own_artifacts;
  List.iter (player t seat).next_cast_keywords ~f:(function
    | `Affinity -> reduction := !reduction + Lazy.force own_artifacts
    | `Flash | `Improvise -> ());
  (* Keep increases and reductions separate until X is bound (CR 601.2f). *)
  if has_spell_rule t ~eval || List.exists def.statics ~f:is_spell_rule
  then
    iter_cast_rules t ~eval seat obj face ~f:(fun ctx -> function
      | Cost_modifier { delta; _ } ->
        let amount = Eval_filter.quantity ctx ~controller:ctx.controller delta in
        if amount > 0 then tax := !tax + amount else reduction := !reduction - amount
      | Grant_cast_keyword { keyword = `Affinity; _ } ->
        reduction := !reduction + Lazy.force own_artifacts
      | _ -> ());
  let life_payments =
    match alt_cost with
    | Some Bolas_citadel_life -> Cr_mana_cost.mana_value printed :: life_payments
    | _ -> life_payments
  in
  { mana = Cr_mana_cost.add_generic raw_cost !tax
  ; life_payments
  ; reduction = !reduction
  }
;;

let effective_spell_cost t seat obj (plan : Dsl.Cast_plan.t) =
  cost_for_face t seat obj ~from_zone:plan.from_zone ~face:plan.face
    ~alt_cost:plan.alt_cost ~additional_costs:plan.additional_costs
;;

let payable_life (p : player_state) =
  if p.protected_until_next_turn then 0 else Int.max 0 p.life
;;

(* Costs during a resolution use the same life budget as casting.
   Offer and execution must agree even when the mana itself costs life. *)
let solve_mana_cost ?sources ?(leave_open = []) t seat cost =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let sources = Option.value_or_thunk sources ~default:(fun () -> untapped_mana_sources ~eval t seat) in
  Cr_mana.solve_payment ~as_any_color:(has_spend_as_any_color t ~eval seat) ~pool:p.mana_pool ~sources ~cost ~leave_open
    ~life_available:(payable_life p) ~damage_loss:(mana_damage_loss ~eval t seat)
    ~krrik_active:(has_krrik t ~eval seat)
    ()
;;

let spell_payment_inputs ?eval ?delve_options t seat (obj : Cr_object.t) ~(face : Dsl.Face_def.selected) =
  let p = player t seat in
  let eval = match eval with Some e -> e | None -> evaluate_battlefield t in
  let def = lookup_def t face.oracle in
  let krrik_active = has_krrik t ~eval seat in
  let delve_cards =
    if List.mem def.extra_keywords Delve ~equal:Cr_keyword.equal
    then List.filter (Option.value delve_options ~default:p.graveyard) ~f:(fun id ->
      not (Ids.Card_instance_id.equal id obj.id))
    else []
  in
  let has_improvise =
    List.mem def.extra_keywords Improvise ~equal:Cr_keyword.equal
    || granted_keyword t ~eval seat obj face `Improvise
  in
  let improvise_artifacts =
    if has_improvise
    then
      List.filter t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some o, Some ev ->
          (not o.phased_out)
          && (not o.tapped)
          && Seat.equal ev.controller seat
          && Evaluated_characteristics.is_artifact ev
        | _ -> false)
    else []
  in
  let convoke_creatures =
    if List.mem def.extra_keywords Convoke ~equal:Cr_keyword.equal
    then
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some o, Some ev
          when (not o.phased_out)
               && (not o.tapped)
               && Seat.equal ev.controller seat
               && Evaluated_characteristics.is_creature ev -> Some (id, ev.colors)
        | _ -> None)
    else []
  in
  krrik_active, delve_cards, improvise_artifacts, convoke_creatures
;;

let improvise_candidates t seat obj ~face =
  let _, _, candidates, _ = spell_payment_inputs t seat obj ~face in
  candidates
;;

let restricted_pool p (face : Dsl.Face_def.selected) =
  List.filter p.restricted_mana ~f:(fun (_, types) ->
    List.exists face.oracle.types ~f:(List.mem types ~equal:Card.Card_type.equal))
;;

(* The initial solve proves affordability. Once a player has selected
   artifacts, reserve their taps and solve the remaining payment from scratch. *)
let solve_spell_payment_with
  ?base_sources
  ?(reserved = [])
  ?delve_options
  ?improvise
  ?improvise_bound
  t
  seat
  (obj : Cr_object.t)
  ~face
  ~cost
  ~extra_life
  ~leave_open
  =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let krrik_active, delve_cards, improvise_artifacts, convoke_creatures =
    spell_payment_inputs ~eval ?delve_options t seat obj ~face
  in
  let chosen = Option.value improvise ~default:[] in
  let assume_tapped = Ids.Card_instance_id.Set.of_list chosen in
  let cost = Cr_mana_cost.reduce_generic cost (List.length chosen) in
  let convoke_creatures = List.filter convoke_creatures ~f:(fun (id, _) -> not (Set.mem assume_tapped id)) in
  let improvise_artifacts =
    match improvise with
    | Some _ -> []
    | None -> improvise_artifacts
  in
  let sources =
    match base_sources with
    | Some cached when Set.is_empty assume_tapped && not (has_paying_for_mana t ~eval) ->
      Lazy.force cached
    | _ ->
      untapped_mana_sources ~eval ~assume_tapped ~paying_for:(proposed_spell t ~controller:seat obj face) t seat
  in
  let sources =
    if List.is_empty reserved then sources else
      List.map sources ~f:(fun source ->
        if List.mem reserved source.source_id ~equal:Ids.Card_instance_id.equal then
          { source with modes = List.filter source.modes ~f:(function
              | Produce_choice { sacrifice_self = true; _ } | Produce_bundle { sacrifice_self = true; _ } -> false
              | _ -> true) }
        else source)
  in
  Cr_mana.solve_payment ~as_any_color:(has_spend_as_any_color t ~eval seat)
    ~pool:p.mana_pool ~sources ~restricted_pool:(restricted_pool p face)
    ~cost
    ~leave_open
    ~life_available:(payable_life p) ~life_due:extra_life ~damage_loss:(mana_damage_loss ~eval t seat)
    ~krrik_active
    ~delve_cards
    ~improvise_artifacts ?improvise_bound
    ~convoke_creatures
    ()
  |> Option.map ~f:(fun payment ->
    match improvise with
    | None -> payment
    | Some improvise_tap -> { payment with improvise_tap })
;;

let solve_spell_payment ?reserved ?delve_options ?improvise ?improvise_bound t seat obj ~face ~cost ~extra_life ~leave_open =
  solve_spell_payment_with ?reserved ?delve_options ?improvise ?improvise_bound t seat obj ~face ~cost ~extra_life ~leave_open
;;

(* CR 106.4, 107.3. X increases only the generic component. Once the
   fixed cost and reservations are met, excess mana may stay in the pool.
   If a mana activation can increase life, the solver may need that
   activation to cover a separate payment even at a smaller X. *)
let payable_x_values t seat ~sources ~upper ~can_pay =
  let descending n = List.init (n + 1) ~f:(fun i -> n - i) in
  let gain =
    Cr_mana.max_mana_life_gain
      ~damage_loss:(mana_damage_loss t seat) sources
  in
  if gain > 0 then List.filter (descending upper) ~f:can_pay
  else if can_pay upper then descending upper
  else if not (can_pay 0) then []
  else (
    let rec maximum lo hi =
      if lo + 1 >= hi then lo
      else (
        let mid = lo + ((hi - lo) / 2) in
        if can_pay mid then maximum mid hi else maximum lo mid)
    in
    descending (maximum 0 upper))
;;


type x_choices = Fixed | Variable of int list

let x_choices t seat ~sources ~upper ~can_pay =
  match upper with
  | None -> Option.some_if (can_pay None) Fixed
  | Some upper ->
    (match payable_x_values t seat ~sources ~upper ~can_pay:(fun x -> can_pay (Some x)) with
     | [] -> None
     | values -> Some (Variable values))
;;

let mana_at (cost : Cr_mana_cost.t) ~chosen_x ~reduction =
  if cost.x_count = 0 then Cr_mana_cost.reduce_generic cost reduction
  else Cr_mana_cost.payable cost ~x:(Option.value_exn chosen_x) ~reduction
;;

let maximum_mana_value cost ~reduction choices =
  let chosen_x = match choices with Fixed -> None | Variable xs -> Some (List.hd_exn xs) in
  Cr_mana_cost.mana_value (mana_at cost ~chosen_x ~reduction)
;;


(* A card can pay only one discard. Reserve one land for retrace before
   checking whether a second discard can replace the life payment. *)
let additional_payment_for t seat ~obj_id ~(additional_costs : Dsl.Additional_cost.t list) =
  let discardable = List.filter (player t seat).hand ~f:(fun id ->
    not (Ids.Card_instance_id.equal id obj_id)) in
  let includes cost = List.mem additional_costs cost ~equal:Dsl.Additional_cost.equal in
  let retrace_lands =
    if includes Retrace_discard_land
    then Some (List.filter discardable ~f:(fun id ->
      Evaluated_characteristics.is_land (characteristics t (obj_exn t id))))
    else None
  in
  let life_or_discard = List.find_map additional_costs ~f:(function
    | Pay_life_or_discard { life } -> Some life
    | Offspring _ | Kicker _ | Pay_x_life | Sacrifice_for_reduction _ | Discard_card | Retrace_discard_land -> None) in
  let required_life =
    if List.length discardable <= Bool.to_int (Option.is_some retrace_lands)
    then Option.value life_or_discard ~default:0 else 0
  in
  let sacrifice_reduction = List.find_map additional_costs ~f:(function
    | Sacrifice_for_reduction { filter; generic } ->
      let eval = evaluate_battlefield t in
      let ctx = filter_context ~source:(obj_exn t obj_id) t ~eval ~controller:seat in
      let candidates = List.filter t.battlefield ~f:(fun id ->
        Option.exists (Map.find eval id) ~f:(fun ev ->
          Seat.equal ev.controller seat && Eval_filter.matches ctx filter (obj_exn t id) ev)) in
      Some (generic, candidates)
    | _ -> None)
  in
  { retrace_lands
  ; discardable
  ; life_or_discard
  ; required_life
  ; discard_required = includes Discard_card
  ; pay_x_life = includes Pay_x_life
  ; sacrifice_reduction }
;;

let additional_payment t seat (plan : Dsl.Cast_plan.t) =
  additional_payment_for t seat ~obj_id:plan.obj_id ~additional_costs:plan.additional_costs
;;

(* CR 601.2g–h. The same permanent can be tapped for mana before it is sacrificed, but
   cannot be sacrificed twice. Return a witness with the first [n] choices payable; other
   selections are rechecked at commitment. *)
let reserve_sacrifices
  t
  seat
  ~distinct
  ~ordered
  ~n
  ~free
  ~(sources : unit -> Cr_mana.Mana_source.t list)
  ~(solve : card_id list -> Cr_mana.Payment_plan.t option)
  =
  let eval = lazy (evaluate_battlefield t) in
  let name id = (Map.find_exn (force eval) id).name in
  let prioritize ids =
    if not distinct
    then ids, List.length ids
    else (
      let seen = ref String.Set.empty in
      let unique, repeats =
        List.partition_tf ids ~f:(fun id ->
          let first = not (Set.mem !seen (name id)) in
          seen := Set.add !seen (name id);
          first)
      in
      unique @ repeats, List.length unique)
  in
  let ordered, count = prioritize ordered in
  if count < n
  then None
  else if free || Option.is_some (solve (List.take ordered n))
  then Some ordered
  else (
    (* An arbitrary mana plan may consume too many candidates, even with a valid
       alternative. Such a plan must change at least one of those sacrifices. Try
       protecting each distinct mode set, sharing work across interchangeable sources such
       as Treasures. *)
    let profiles =
      lazy
        (sources ()
         |> List.map ~f:(fun source ->
           let losses =
             List.filter_map source.modes ~f:(function
               | (Produce_choice { self_damage; _ } | Produce_bundle { self_damage; _ })
                 when self_damage > 0 ->
                 Some (mana_damage_loss t seat source.source_id self_damage)
               | _ -> None)
           in
           source.source_id, (source.modes, losses))
         |> Ids.Card_instance_id.Map.of_alist_exn)
    in
    let seen = Hash_set.Poly.create () in
    let rec search reserved =
      let key = List.sort reserved ~compare:Ids.Card_instance_id.compare in
      if Hash_set.mem seen key
      then None
      else (
        Hash_set.add seen key;
        Option.bind (solve reserved) ~f:(fun plan ->
          let spent, available =
            List.partition_tf ordered ~f:(fun id ->
              List.exists plan.activations ~f:(fun act ->
                act.sacrifice_self && Ids.Card_instance_id.equal id act.source_id))
          in
          let available, count = prioritize available in
          if count >= n
          then Some (available @ spent)
          else (
            let profile id = Map.find_exn (force profiles) id in
            List.stable_dedup spent ~compare:(fun a b ->
              if distinct
              then Ids.Card_instance_id.compare a b
              else [%compare: Cr_mana.Mana_mode.t list * int list] (profile a) (profile b))
            |> List.find_map ~f:(fun id -> search (id :: reserved)))))
    in
    search [])
;;

let spell_sacrifice_range
  t
  seat
  obj
  ~face
  ~(cost : Cr_mana_cost.t)
  ~extra_life
  ~leave_open
  ~generic
  ~cards
  =
  let sources () =
    untapped_mana_sources ~paying_for:(proposed_spell t ~controller:seat obj face) t seat
  in
  let witness n =
    let cost = Cr_mana_cost.reduce_generic cost (n * generic) in
    reserve_sacrifices
      t
      seat
      ~distinct:false
      ~ordered:cards
      ~n
      ~free:false
      ~sources
      ~solve:(fun reserved ->
        solve_spell_payment ~reserved t seat obj ~face ~cost ~extra_life ~leave_open)
  in
  let max = List.length cards in
  (* Beyond the last generic symbol, extra sacrifices can only remove available mana
     sources. Any payable larger set has a payable subset. *)
  let limit = Int.min max ((cost.generic + generic - 1) / generic) in
  let rec lowest n =
    if n > limit
    then None
    else (
      match witness n with
      | None -> lowest (n + 1)
      | Some ordered ->
        let rec highest m =
          if m <= n || Option.is_some (witness m) then m else highest (m - 1)
        in
        Some (n, highest max, ordered))
  in
  lowest 0
;;

let spell_payments ?base_sources t seat obj ~(face : Dsl.Face_def.selected)
    ~cost:{ mana; life_payments; reduction } ~extra ~leave_open =
  let p = player t seat in
  if Option.exists extra.retrace_lands ~f:List.is_empty
     || (extra.discard_required
         && List.length extra.discardable
            <= Bool.to_int (Option.is_some extra.retrace_lands))
  then None
  else (
    let eval = evaluate_battlefield t in
    let max_reduction = reduction + Option.value_map extra.sacrifice_reduction ~default:0
        ~f:(fun (generic, cards) -> generic * List.length cards) in
    let life_due = List.sum (module Int) life_payments ~f:Fn.id + extra.required_life in
    let sources =
      match base_sources with
      | Some cached when not (has_paying_for_mana t ~eval) -> Lazy.force cached
      | _ -> untapped_mana_sources ~eval ~paying_for:(proposed_spell t ~controller:seat obj face) t seat
    in
    let damage_loss = mana_damage_loss ~eval t seat in
    let life_available = payable_life p in
    let upper =
      if mana.x_count > 0
      then (
        let krrik_active, delve_cards, improvise_artifacts, convoke_creatures =
          spell_payment_inputs ~eval t seat obj ~face
        in
        Some (Cr_mana.max_affordable_x ~as_any_color:(has_spend_as_any_color t ~eval seat) ~pool:p.mana_pool ~sources ~restricted_pool:(restricted_pool p face) ~cost:mana ~reduction:max_reduction
          ~life_available ~life_due ~damage_loss ~krrik_active
          ~delve_cards ~improvise_artifacts ~convoke_creatures ()))
      (* CR 107.3b. A cost that bypasses printed X fixes its value at zero. *)
      else if face.printed.x_count > 0 then Some 0
      else None
    in
    let upper =
      if extra.pay_x_life then (
        let limit = Int.max 0 (life_available - life_due + Cr_mana.max_mana_life_gain ~damage_loss sources) in
        Some (Option.value_map upper ~default:limit ~f:(Int.min limit)))
      else upper
    in
    let can_pay chosen_x =
      let cost = mana_at mana ~chosen_x ~reduction in
      let extra_life = life_due + if extra.pay_x_life then Option.value_exn chosen_x else 0 in
      match extra.sacrifice_reduction with
      | None | Some (_, []) ->
        Option.is_some (solve_spell_payment_with ?base_sources t seat obj ~face ~cost ~extra_life ~leave_open)
      | Some (generic, cards) ->
        Option.is_some (spell_sacrifice_range t seat obj ~face ~cost ~extra_life ~leave_open ~generic ~cards)
    in
    x_choices t seat ~sources ~upper ~can_pay)
;;

(* CR 601.2a–c. The card will have left its old zone by the time the
   player announces targets. This applies to every mode of a graveyard cast. *)
let legal_modes t ~caster ~is_instant ~obj_id ?x modes =
  List.filter modes ~f:(fun (_, body) ->
    let spec = Dsl.Effect.target (Core body) in
    not (List.is_empty (enumerate_targets_for_spec t ~caster ~is_instant ~exclude_id:obj_id ?x spec)))
;;

(* Seeing the card never grants a play. An active play permission includes
   a private look even when no face matches or can currently be paid for.
   Multiple sources compose, with a public reveal taking precedence. *)
let library_top_access t ~eval seat =
  if not (has_library_top t ~eval)
  then `Hidden, []
  else (
    let visibility = ref `Hidden in
    let look ~public =
      match !visibility, public with
      | _, true -> visibility := `Public
      | `Hidden, false -> visibility := `Private
      | (`Private | `Public), false -> ()
    in
    let grants = ref [] in
    iter_statics ~controller:seat
      ~matches_static:(function Look_at_library_top _ | Play_from_top _ -> true | _ -> false)
      t ~eval ~f:(fun ctx -> function
      | Look_at_library_top { public } -> look ~public
      | Play_from_top { cond; filter; lands; pay_life } ->
        let value q = Eval_filter.quantity ctx ~controller:seat q in
        if static_condition ctx ~value cond then (
          look ~public:false;
          grants := (ctx, filter, lands, pay_life) :: !grants)
      | _ -> ());
    !visibility, !grants)
;;

let library_top_visibility t ~eval seat = fst (library_top_access t ~eval seat)

(* CR 601.2g–h, 602.2b. Mana abilities precede payment. Protect each
   resource still needed for the activation, without blocking unrelated
   abilities on the same permanent. *)
let activation_sources ?base_sources ?(reserved = []) t seat (obj : Cr_object.t) (ab : Dsl.Activated_ability_def.t) =
  let eval = evaluate_battlefield t in
  let cost = ab.cost in
  let assume_tapped =
    let taps = if Option.is_some cost.tap_matching || Option.is_some cost.crew then reserved else [] in
    Ids.Card_instance_id.Set.of_list (if cost.tap_self then obj.id :: taps else taps)
  in
  let reserved =
    if cost.sacrifice_self || Option.is_some cost.remove_counters
    then obj.id :: reserved else reserved
  in
  let counter_uses =
    Option.bind cost.remove_counters ~f:(fun (kind, n) ->
      Option.bind (counter_mana_ability (active_rules t (characteristics t obj)))
        ~f:(fun (spent, per_use, _, _) ->
          Option.some_if (Counter_kind.equal kind spent) ((Cr_object.counter_count obj kind - n) / per_use)))
  in
  let raw_sources =
    match base_sources with
    | Some cached when Set.is_empty assume_tapped && not (has_paying_for_mana t ~eval) ->
      Lazy.force cached
    | _ ->
      untapped_mana_sources ~eval ~paying_for:(obj, characteristics t obj) ~assume_tapped t seat
  in
  if List.is_empty reserved
  then raw_sources
  else
    List.filter_map raw_sources ~f:(fun source ->
      if not (List.mem reserved source.source_id ~equal:Ids.Card_instance_id.equal)
      then Some source
      else (
        let modes = List.filter_map source.modes ~f:(function
          | Produce_choice { sacrifice_self = true; _ } | Produce_bundle { sacrifice_self = true; _ } -> None
          | Nontapping m when Ids.Card_instance_id.equal obj.id source.source_id ->
            let uses = Option.value counter_uses ~default:m.uses in
            Option.some_if (uses > 0) (Cr_mana.Mana_mode.Nontapping { m with uses })
          | mode -> Some mode)
        in
        Option.some_if (not (List.is_empty modes)) { source with modes }))
;;

let activation_life_cost p (ab : Dsl.Activated_ability_def.t) =
  ab.cost.pay_life + if ab.cost.pay_commander_colors_life then List.length p.commander_colors else 0
;;

let activation_resources_available (obj : Cr_object.t) (ab : Dsl.Activated_ability_def.t) ~sick =
  (not ab.cost.tap_self || (not obj.tapped && not sick))
  && Option.value_map ab.cost.remove_counters ~default:true ~f:(fun (ck, n) ->
    Cr_object.counter_count obj ck >= n)
;;

let solve_with_sources ?(leave_open = []) t seat ~sources (ab : Dsl.Activated_ability_def.t) ~chosen_x =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let life_due = activation_life_cost p ab in
  Cr_mana.solve_payment ~as_any_color:(has_spend_as_any_color t ~eval seat) ~pool:p.mana_pool ~sources
    ~cost:(mana_at ab.cost.mana ~chosen_x ~reduction:0) ~leave_open ~life_available:(payable_life p) ~life_due ~damage_loss:(mana_damage_loss ~eval t seat)
    ~krrik_active:(has_krrik t ~eval seat)
    ()
;;

let solve_activation ?reserved ?(leave_open = []) t seat obj ab ~chosen_x =
  solve_with_sources ~leave_open t seat ~sources:(activation_sources ?reserved t seat obj ab) ab ~chosen_x
;;

let activation_payments ?base_sources t seat obj (ab : Dsl.Activated_ability_def.t) =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let sources = activation_sources ?base_sources t seat obj ab in
  let upper =
    if ab.cost.mana.x_count = 0 then None
    else Some (Cr_mana.max_affordable_x ~as_any_color:(has_spend_as_any_color t ~eval seat) ~pool:p.mana_pool ~sources ~cost:ab.cost.mana
      ~life_available:(payable_life p) ~life_due:(activation_life_cost p ab)
      ~damage_loss:(mana_damage_loss ~eval t seat)
      ~krrik_active:(has_krrik t ~eval seat)
      ())
  in
  let can_pay chosen_x = Option.is_some (solve_with_sources t seat ~sources ab ~chosen_x) in
  x_choices t seat ~sources ~upper ~can_pay
;;

let crew_power t id =
  let ev = Map.find_exn (evaluate_battlefield t) id in
  (* CR 111.3, 702.122a. Only the ability changes the crew contribution. *)
  let bonus = if Evaluated_characteristics.has_keyword ev Crew_power_plus_two then 2 else 0 in
  Evaluated_characteristics.effective_power ev + bonus
;;

(* A donation recipient is a second target (or the only one for Yes Man
   and Humble Defector). Other payment choices, such as crew, do not target. *)
let activation_options t seat (obj : Cr_object.t) (ab : Dsl.Activated_ability_def.t) =
  let eval = evaluate_battlefield t in
  let own pred =
    List.filter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev -> Seat.equal ev.controller seat && not (obj_exn t id).phased_out && pred id ev
      | None -> false)
  in
  let other id = not (Ids.Card_instance_id.equal id obj.id) in
  let untapped id = not (obj_exn t id).tapped in
  let label id =
    let o = obj_exn t id in
    let shown_id = projected_id t ~viewer:(Some seat) id in
    sprintf "%s (#%d)" (Cr_object.name o) (Ids.Card_instance_id.to_int shown_id)
  in
  let ctx = filter_context ~source:obj t ~eval ~controller:seat in
  match Dsl.Effect.recipient_choice ab.body, ab.body, ab.cost.crew with
  | Some (_, who), _, _ ->
    let recipients = enumerate_targets_for_spec t ~caster:seat (who :> Target_spec.t) in
    Some (1, 1, List.filter_map recipients ~f:(function
      | Some (Player s) -> Some (Seat.to_string s, Choose_recipient s)
      | _ -> None))
  | _, Core (Add_mana { mana = Chosen_player symbol; _ }), _ ->
    Some (1, 1, List.map (alive_seats t) ~f:(fun s ->
      Seat.to_string s, Pay_mana_mode (None, s, symbol)))
  | _, Core (Add_mana { mana = (Fixed _ | Any_color) as mana; _ }), _
    when Option.is_some ab.cost.tap_matching ->
    let filter = Option.value_exn ab.cost.tap_matching in
    let ids = own (fun id ev ->
      untapped id && Eval_filter.matches ctx filter (obj_exn t id) ev)
    in
    let pay id sym = Pay_mana_mode (Some id, seat, sym) in
    Some (1, 1, List.concat_map ids ~f:(fun id ->
      match mana with
      | Fixed symbol -> [ label id, pay id symbol ]
      | Any_color -> List.map Card.Color.all ~f:(fun c ->
          sprintf "%s — {%s}" (label id) (Card.Color.to_symbol c), pay id (Color c))
      | Chosen_player _ | Split _ -> assert false))
  | _, _, _ when Option.is_some ab.cost.tap_matching ->
    let filter = Option.value_exn ab.cost.tap_matching in
    let ids =
      own (fun id ev ->
        (not ab.cost.tap_self || other id) && untapped id
        && Eval_filter.matches ctx filter (obj_exn t id) ev
        && Option.is_some (solve_activation ~reserved:[ id ] t seat obj ab ~chosen_x:None))
    in
    Some (1, 1, List.map ids ~f:(fun id -> label id, Pay_card id))
  | _, _, _ when Option.exists ab.cost.sacrifice_matching ~f:(fun s -> Poly.equal s.count `X) ->
    let cost = Option.value_exn ab.cost.sacrifice_matching in
    let ids = own (fun id ev ->
      (not ab.cost.sacrifice_self || other id)
      && Eval_filter.matches ctx cost.filter (obj_exn t id) ev)
    in
    if List.is_empty ids then None
    else Some (0, List.length ids, List.map ids ~f:(fun id -> label id, Pay_card id))
  | _, _, Some required ->
    let ids = own (fun id ev -> other id && untapped id && Evaluated_characteristics.is_creature ev) in
    let power id = crew_power t id in
    let ids = List.stable_sort ids ~compare:(fun a b -> Int.compare (power b) (power a)) in
    let rec minimum n left = function
      | _ when left <= 0 -> n
      | [] -> n + 1
      | id :: rest -> minimum (n+1) (left - power id) rest
    in
    Some (minimum 0 required ids, List.length ids,
          List.map ids ~f:(fun id -> sprintf "%s — power %d" (label id) (power id), Pay_card id))
  | _ ->
    let c = ab.cost in
    let sacrifice n pred =
      if n <= 0 then None
      else Some (n, own (fun id ev -> (not c.sacrifice_self || other id) && pred id ev))
    in
    let sacrifices = List.filter_opt
      [ sacrifice c.sacrifice_artifacts (fun _ ev -> Evaluated_characteristics.is_artifact ev)
      ; sacrifice c.sacrifice_nonlands (fun _ ev -> not (Evaluated_characteristics.is_land ev))
      ; sacrifice c.sacrifice_creatures (fun _ ev -> Evaluated_characteristics.is_creature ev)
      ; Option.bind c.sacrifice_matching ~f:(fun cost ->
          match cost.count with
          | `X -> None
          | `Fixed n ->
            sacrifice n (fun id ev -> Eval_filter.matches ctx cost.filter (obj_exn t id) ev))
      ; Option.bind c.sacrifice_token_named ~f:(fun name ->
          sacrifice 1 (fun id ev -> (obj_exn t id).is_token && String.equal ev.name name))
      ]
    in
    let reserve n ids =
      (* Keep the usual artifact prompt order. A rock may tap before
         being sacrificed, whereas spending a Treasure consumes it. *)
      let ordered =
        if c.sacrifice_artifacts <= 0 then ids
        else (
          let last, first = List.partition_tf ids ~f:(fun id ->
            List.mem (Map.find_exn eval id).subtypes Treasure ~equal:Subtype.equal)
          in
          first @ last)
      in
      let distinct = Option.exists c.sacrifice_matching ~f:(fun s -> s.different_names) in
      reserve_sacrifices t seat ~distinct ~ordered ~n
        ~free:(c.mana.x_count > 0 || Cr_mana_cost.equal c.mana Cr_mana_cost.zero)
        ~sources:(fun () -> activation_sources t seat obj ab)
        ~solve:(fun reserved -> solve_activation ~reserved t seat obj ab ~chosen_x:None)
      |> Option.value ~default:[]
    in
    let p = player t seat in
    let groups = List.filter_opt
      [ Option.map (List.hd sacrifices) ~f:(fun (n, ids) -> "Sacrifice", n, reserve n ids)
      ; Option.some_if c.discard_card ("Discard", 1, p.hand)
      ; Option.some_if (c.exile_gy_cards > 0) ("Exile", c.exile_gy_cards,
          List.filter_map (ctx.world.graveyard seat) ~f:(fun (card, ev) ->
            Option.some_if (Eval_filter.matches ctx c.exile_gy_filter card ev) card.id))
      ]
    in
    match groups with
    | [] -> None
    | _ when c.mana.x_count > 0 || List.length sacrifices > 1
             || List.exists groups ~f:(fun (_, n, ids) -> List.length ids < n) ->
      Some (1, 1, [])
    | _ ->
      (* One prompt keeps every payment provisional. A default selection
         of the first [count] options must satisfy every component. *)
      let count = List.sum (module Int) groups ~f:(fun (_, n, _) -> n) in
      let first, rest = List.unzip (List.map groups ~f:(fun (verb, n, ids) ->
        let prefix = if n = count then "" else sprintf "%s %d — " verb n in
        let choices = List.map ids ~f:(fun id -> prefix ^ label id, Pay_card id) in
        List.take choices n, List.drop choices n))
      in
      Some (count, count, List.concat first @ List.concat rest)
;;

(* CR 602.2b, 734.1. Check the chosen objects, including current
   control and phasing, before paying any part of the ability. *)
let activation_payment_valid t seat (obj : Cr_object.t) (ab : Dsl.Activated_ability_def.t) payment =
  let ev = Map.find (evaluate_battlefield t) obj.id in
  let sick = Option.exists ev ~f:(summoning_sick obj) in
  Zone.equal ab.from_zone obj.zone
  && (if Zone.equal obj.zone Battlefield
      then not obj.phased_out && Option.exists ev ~f:(fun e ->
        Seat.equal e.controller seat && not e.abilities_removed)
      else Seat.equal obj.owner seat)
  && activation_resources_available obj ab ~sick
  && match activation_options t seat obj ab with
     | None -> false
     | Some (min, max, options) ->
       let n = List.length payment in
       n >= min && n <= max && List.for_all payment ~f:(fun choice ->
         List.exists options ~f:(fun (_, valid) -> Poly.equal choice valid))
;;

let offer_activation_payment t seat (obj : Cr_object.t) (plan : activation_plan)
    (min_choices, max_choices, options) =
  let ability = plan.ability in
  let cost = ability.cost in
  let header = Cr_object.name obj ^ " — " ^ ability.label in
  let header =
    if cost.sacrifice_creatures + cost.sacrifice_artifacts + cost.sacrifice_nonlands > 1
       || (Option.is_some cost.sacrifice_matching && max_choices > 1)
    then header ^ "\nIf you own all the sacrifices, select them in graveyard order, bottom first."
    else header
  in
  t.pending_internal_choices <- [];
  t.pending_prompt <- Some (seat, Choose_options
    { header
    ; min_choices; max_choices; options = List.map options ~f:fst });
  t.pending_continuation <- Some (Choose_activation_payment
    { plan; candidates = List.map options ~f:snd })
;;

let land_count t seat =
  Map.count (evaluate_battlefield t) ~f:(fun ev ->
    Seat.equal ev.controller seat && Evaluated_characteristics.is_land ev)
;;

(* The upkeep player chooses one of their own opponents. Targeting
   restrictions such as hexproof still see the ability's controller. *)
let oath_targets t ~controller ~upkeep =
  if not (player t upkeep).alive then []
  else (
    let count = land_count t upkeep in
    let legal = enumerate_targets_for_spec t ~caster:controller (`Player Player_rel.Any) in
    List.filter_map (opponents_in_game t upkeep) ~f:(fun s ->
      let target = Action.Target.Player s in
      Option.some_if
        (List.mem legal (Some target) ~equal:(Option.equal Action.Target.equal)
         && land_count t s > count)
        target))
;;

(* The same bindings apply to every target when announcing a spell or
   ability, changing its targets (CR 115.7) and rechecking them (CR 608.2b).
   Hexproof sees the controller even when someone else chooses the target. *)
let candidates_for_item t (item : stack_item) spec =
  let caster = item.controller in
  let eligible =
    match item.kind with
    | Spell { plan; _ } ->
      let is_instant = List.mem plan.face.oracle.types Instant ~equal:Card.Card_type.equal in
      enumerate_targets_for_spec t ~caster ~is_instant
        ~source:(obj_exn t plan.obj_id) ?x:plan.chosen_x spec
    | Activated { source; chosen_x; _ } ->
      enumerate_targets_for_spec t ~caster ~source:(filter_source t source) ?x:chosen_x spec
    | Triggered tr ->
      enumerate_targets_for_spec t ~caster ~source:(filter_source t tr.source)
        ?affected:tr.affected_seat ~trigger_amount:tr.trigger_amount spec
  in
  List.filter_map eligible ~f:(function
    | Some (Stack_item id) when Ids.Stack_item_id.equal item.stack_id id -> None
    | candidate -> candidate)
;;

let primary_candidates t (item : stack_item) =
  match item.kind, item.target with
  | Triggered { eff = Special Oath_land; affected_seat; _ }, _ ->
    Option.value_map affected_seat ~default:[] ~f:(fun upkeep ->
      oath_targets t ~controller:item.controller ~upkeep)
  | Triggered { eff = Special Grasp_of_fate_etb; _ }, Some (Permanent first) ->
    let version = List.Assoc.find_exn item.target_versions first ~equal:Ids.Card_instance_id.equal in
    let eval = evaluate_battlefield t in
    List.filter (candidates_for_item t item item.target_rule) ~f:(function
      | Permanent id -> Seat.equal (Map.find_exn eval id).controller version.controller_at_choice
      | _ -> false)
  | _ -> candidates_for_item t item item.target_rule
;;

let spell_targets t ~caster ~obj_id ?x (face : Dsl.Face_def.selected) alt_cost =
  let spell = Dsl.Cast_plan.spell face alt_cost in
  let is_instant = List.mem face.oracle.types Instant ~equal:Card.Card_type.equal in
  let exclude_id = match face.kind with Prepared_spell -> None | _ -> Some obj_id in
  let legal spec = enumerate_targets_for_spec t ~caster ~is_instant ?exclude_id ?x spec in
  let spec = Dsl.Spell.target spell in
  let body = Dsl.Spell.body spell in
  match body with
  | Core (Move_object (From_graveyard_up_to _)) -> [ None ]
  | _ when Option.is_some (Dsl.Effect.secondary_target body) ->
    let others = legal (Option.value_exn (Dsl.Effect.secondary_target body)) in
    List.filter (legal spec) ~f:(fun primary ->
      List.exists others ~f:(fun secondary -> not (Option.equal Action.Target.equal primary secondary)))
  | Core (Modal { modes; min_choices; _ }) when
      List.length (legal_modes t ~caster ~is_instant ~obj_id ?x modes) < min_choices -> []
  | Core (Change_control { control = Give (_, who); _ }) when List.is_empty (legal (who :> Target_spec.t)) -> []
  | Core (Change_control { control = Exchange _; _ }) ->
    let eval = evaluate_battlefield t in
    let options = legal spec in
    List.filter options ~f:(function
      | Some (Permanent a) ->
        List.exists options ~f:(function
          | Some (Permanent b) when not (Ids.Card_instance_id.equal a b) ->
            List.exists (Map.find_exn eval a).types ~f:(fun ty ->
              List.mem (Map.find_exn eval b).types ty ~equal:Card.Card_type.equal)
          | _ -> false)
      | _ -> false)
  | _ -> legal spec
;;

(* The public priority choice identifies the target. For a filter involving
   X, offer the union over payable Xs, then present just the legal Xs for
   that target (including noncontiguous sets under Or/Not). For constant
   filters share the cost calculation and the original target order. *)
let target_choices ~uses_x ~targets ~payments =
  let fixed = lazy (targets None) in
  if not uses_x && List.is_empty (force fixed) then []
  else
    match payments () with
    | None -> []
    | Some (Variable values) when uses_x ->
      let by_x = List.map values ~f:(fun x -> x, targets (Some x)) in
      List.concat_map by_x ~f:snd
      |> List.stable_dedup ~compare:(Option.compare Action.Target.compare)
      |> List.map ~f:(fun target ->
        let legal = List.filter_map by_x ~f:(fun (x, offered) ->
          Option.some_if (List.mem offered target ~equal:(Option.equal Action.Target.equal)) x)
        in
        target, Variable legal)
    | Some choices -> List.map (force fixed) ~f:(fun target -> target, choices)
;;

let activation_choices ?base_sources t seat (obj : Cr_object.t) (ability : Dsl.Activated_ability_def.t) =
  let eff = ability.body in
  let spec = Dsl.Effect.activation_target eff in
  let targets x =
    let enumerate rule = enumerate_targets_for_spec t ~caster:seat ~source:obj ?x rule in
    let targets = enumerate spec in
    let targets =
      match Dsl.Effect.secondary_target eff with
      | None -> targets
      | Some rule ->
        let others = enumerate rule in
        List.filter targets ~f:(fun first ->
          List.exists others ~f:(fun second -> not (Option.equal Action.Target.equal first second)))
    in
    match eff with
    | Core (Up_to_one_target _) -> None :: targets
    | Core (Attach_self `Reconfigure) when Option.is_some obj.attached_to -> None :: targets
    | _ -> targets
  in
  let uses_x = Target_spec.uses_x spec || Option.exists (Dsl.Effect.secondary_target eff) ~f:Target_spec.uses_x in
  target_choices ~uses_x ~targets
    ~payments:(fun () -> activation_payments ?base_sources t seat obj ability)
;;

let activation_x_choices t seat (plan : activation_plan) =
  List.Assoc.find (activation_choices t seat (obj_exn t plan.obj_id) plan.ability)
    (Dsl.Bound_targets.primary plan.targets) ~equal:(Option.equal Action.Target.equal)
;;

let spell_choices ?base_sources t seat (obj : Cr_object.t) ~from_zone ~face ~alt_cost ~additional_costs ~leave_open =
  let spell = Dsl.Cast_plan.spell face alt_cost in
  let uses_x =
    match Dsl.Spell.body spell with
    | Core (Modal { modes; _ }) ->
      List.exists modes ~f:(fun (_, body) -> Target_spec.uses_x (Dsl.Effect.target (Core body)))
    | eff -> Target_spec.uses_x (Dsl.Spell.target spell)
             || Option.exists (Dsl.Effect.secondary_target eff) ~f:Target_spec.uses_x
  in
  let cost = lazy (cost_for_face t seat obj ~from_zone ~face ~alt_cost ~additional_costs) in
  let payments () =
    let extra = additional_payment_for t seat ~obj_id:obj.id ~additional_costs in
    spell_payments ?base_sources t seat obj ~face ~cost:(force cost) ~extra ~leave_open
  in
  let targets x = spell_targets t ~caster:seat ~obj_id:obj.id ?x face alt_cost in
  target_choices ~uses_x ~targets ~payments
  |> List.map ~f:(fun (target, choices) ->
    let { mana; reduction; _ } = force cost in
    target, (choices, maximum_mana_value mana ~reduction choices))
;;

let spell_x_choices t seat (plan : Dsl.Cast_plan.t) ~leave_open =
  let choices = spell_choices t seat (obj_exn t plan.obj_id)
      ~from_zone:plan.from_zone ~face:plan.face ~alt_cost:plan.alt_cost
      ~additional_costs:plan.additional_costs ~leave_open
  in
  List.Assoc.find choices (Dsl.Bound_targets.primary plan.targets)
    ~equal:(Option.equal Action.Target.equal)
;;

(* CR 118.8–9. Each permission either fixes one alternative or permits
   the normal selection. Optional additional costs compose with either. *)
type permission = Normal | Retracing | Forced of Dsl.Alt_cost.t

let additional_options costs =
  List.fold_right costs ~init:[ [], "" ] ~f:(fun cost options ->
    let include_cost label = List.map options ~f:(fun (cs, tag) -> cost :: cs, label ^ tag) in
    match cost with
    | Dsl.Additional_cost.Offspring _ -> options @ include_cost " [Offspring]"
    | Kicker _ -> options @ include_cost " [Kicked]"
    | Pay_life_or_discard _ | Pay_x_life | Sacrifice_for_reduction _ | Discard_card | Retrace_discard_land -> include_cost "")
;;

let legal_priority_choices_with_internal t seat
  : (Action.Legal_choice.t * internal_action) list
  =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let base_sources = lazy (untapped_mana_sources ~eval t seat) in
  let can_sorcery =
    Seat.equal seat t.active_seat && Phase.is_main t.phase && List.is_empty t.stack
  in
  let controls_commander =
    List.exists t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev ->
        (not o.phased_out) && o.is_commander && Seat.equal ev.controller seat
      | _ -> false)
  in
  let out = ref [] in
  let viewer = Some seat in
  let push (choice : Action.Legal_choice.t) internal =
    let choice =
      match choice with
      | Cast_spell ({ target = Some tgt; _ } as c) ->
        Action.Legal_choice.Cast_spell { c with target = Some (projected_target t ~viewer tgt) }
      | Pass | Play_land _ | Special_action _ | Cast_spell { target = None; _ } -> choice
    in
    out := (choice, internal) :: !out
  in
  let top_access = lazy (snd (library_top_access t ~eval seat)) in
  let top_permits ~is_land ~life obj ev =
    List.exists (Lazy.force top_access) ~f:(fun (ctx, filter, lands, pay_life) ->
      (if is_land then lands else Bool.equal pay_life life)
      && Eval_filter.matches ctx filter obj ev)
  in
  let grants = List.filter t.play_permissions ~f:(fun grant -> Seat.equal grant.player seat) in
  let cards_in zone =
    List.concat_map t.seats ~f:(fun owner ->
      let p = player t owner in
      match zone with Zone.Exile -> p.exile | Graveyard -> p.graveyard | _ -> [])
  in
  (* 1. Land plays from hand, top of library (Citadel / Reality Chip), and impulse exile *)
  let extra_land_drops =
    List.fold t.battlefield ~init:p.extra_land_drops_this_turn ~f:(fun acc id ->
      match find_obj t id, Map.find eval id with
      | Some perm, Some ev
        when (not perm.phased_out)
             && (not ev.abilities_removed)
             && Seat.equal ev.controller seat ->
        List.fold
          (active_rules t ev).statics
          ~init:acc
          ~f:(fun a -> function
            | Additional_land_drops n -> a + Int.max 0 n
            | _ -> a)
      | _ -> acc)
  in
  if can_sorcery && t.lands_played_this_turn < 1 + extra_land_drops
  then (
    let consider_land from_zone id =
      let obj = obj_exn t id in
      let def = lookup_def t (off_battlefield_face obj) in
      let permitted face =
        if Zone.equal from_zone Hand then true
        else
          let ev = characteristics t face in
          if Zone.equal from_zone Library then top_permits ~is_land:true ~life:false obj ev
          else List.exists grants ~f:(permission_applies t ~seat obj ev)
      in
      if Card.Oracle_card.is_land (off_battlefield_face obj) && permitted obj
      then
        push
          (Action.Legal_choice.Play_land { card_id = id; card_name = Cr_object.physical_name obj })
          (Int_play_land { obj_id = id; from_zone; back_land = None });
      Option.iter (Dsl.Face_def.back_land def.faces) ~f:(fun mdfc ->
        let face = Dsl.Face_def.land_oracle (off_battlefield_face obj) mdfc in
        if permitted { obj with copy_of = Some (Printed_characteristics.of_oracle face) } then
        push
          (Action.Legal_choice.Play_land
             { card_id = id
             ; card_name =
                 sprintf "%s // %s [Land]" (Dsl.front_face_name (Cr_object.physical_name obj)) mdfc.name
             })
          (Int_play_land { obj_id = id; from_zone; back_land = Some mdfc }))
    in
    List.iter p.hand ~f:(consider_land Hand);
    if not (List.is_empty (force top_access)) then Option.iter (List.hd p.library) ~f:(consider_land Library);
    List.iter [ Zone.Exile; Graveyard ] ~f:(fun zone ->
      if List.exists grants ~f:(fun grant -> grant.lands && Zone.equal grant.zone zone)
      then List.iter (cards_in zone) ~f:(consider_land zone)));
  (* 2. Casting spells from Command Zone, Hand, Top of Library, Graveyard
     (Flashback/Retrace/Emry), Impulse Exile *)
  let consider_spell ?(granted_by = []) ~(from_zone : Zone.t) permission id =
    let obj = obj_exn t id in
    let def = lookup_def t (off_battlefield_face obj) in
    let zone_tag =
      match permission, from_zone with
      | Forced Bolas_citadel_life, _ -> " [Citadel]"
      | Forced (Flashback _), _ -> " [Flashback]"
      | Forced (Foretell _), _ -> " [Foretold]"
      | Retracing, _ -> " [Retrace]"
      | _, Library -> " [Top]"
      | _, Exile -> " [Exile]"
      | _, Graveyard -> " [GY]"
      | _ -> ""
    in
    let consider_face ((face : Dsl.Face_def.selected), required_alt) =
      let timing_ok =
        can_sorcery
        || Card.Oracle_card.is_instant_speed face.oracle
        || List.mem (lookup_def t face.oracle).extra_keywords Flash ~equal:Cr_keyword.equal
        || granted_keyword t ~eval seat obj face `Flash
      in
      (* CR 116.2, 702.62, 702.143. Neither special action casts a spell, chooses a
         target, nor uses the stack. *)
      let offer_special () =
        if Zone.equal from_zone Hand && Poly.equal face.kind Primary
        then (
          let special action cost =
            if Option.is_some (solve_mana_cost ~sources:(Lazy.force base_sources) t seat cost)
            then (
              let public =
                match action with
                | `Suspend n -> `Suspend n
                | `Foretell _ -> `Foretell
              in
              push
                (Action.Legal_choice.Special_action
                   { card_id = id
                   ; card_name = Cr_object.physical_name obj
                   ; action = public
                   ; cost = Cr_mana_cost.to_string cost
                   })
                (Int_exile_from_hand { obj_id = id; action; cost }))
          in
          List.iter def.alt_costs ~f:(function
            | Suspend { cost; time; _ } when timing_ok -> special (`Suspend time) cost
            | Foretell cost when Seat.equal t.active_seat seat ->
              special (`Foretell cost) (Cr_mana_cost.make ~generic:2 [])
            | _ -> ()))
      in
      let permitted =
        (match permission with Forced _ -> Option.is_none required_alt | Normal | Retracing -> true)
        && (if Zone.equal from_zone Library then
              let _, ev = proposed_spell t ~controller:seat obj face in
              let life = match permission with Forced Bolas_citadel_life -> true | _ -> false in
              top_permits ~is_land:false ~life obj ev
            else if List.is_empty granted_by then true
            else
              let _, ev = proposed_spell t ~controller:seat obj face in
              List.exists granted_by ~f:(fun grant ->
                permission_applies t ~seat obj ev grant
                && (match grant.mode, face.kind with
                    | On_adventure, Adventure_spell -> false
                    | _ -> true)))
      in
      if permitted && timing_ok && not (Card.Oracle_card.is_land face.oracle)
      then (
        let face_tag, alternatives =
          match face.kind with
          | Primary -> "", def.alt_costs
          | Split_half | Mdfc_back | Adventure_spell ->
            " [" ^ face.oracle.name ^ "]", []
          | Prepared_spell -> " [Prepared]", []
          | Face_down_disguise -> " [Disguise]", []
        in
        let costs = match permission with
          | Retracing -> Dsl.Additional_cost.Retrace_discard_land :: face.additional_costs
          | Normal | Forced _ -> face.additional_costs
        in
        let offer alt_cost tag =
          List.iter (additional_options costs) ~f:(fun (additional_costs, extra_tag) ->
            let choices =
              spell_choices ~base_sources t seat obj ~from_zone ~face ~alt_cost ~additional_costs ~leave_open:[]
            in
            List.iter choices ~f:(fun (target, (_, effective_mana_value)) ->
              let plan =
                let plan = Dsl.Cast_plan.create ~obj_id:id ~from_zone ~face ~alt_cost ~additional_costs ~target in
                match granted_by with
                | [] -> plan
                | grant :: _ -> Dsl.Cast_plan.with_stack_exit plan grant.stack_exit
              in
              push
                (Action.Legal_choice.Cast_spell
                   { card_id = id
                   ; card_name = Cr_object.physical_name obj ^ zone_tag ^ face_tag ^ tag ^ extra_tag
                   ; from_command_zone = Zone.equal from_zone Command
                   ; effective_mana_value
                   ; target
                   })
                (Int_cast_spell plan)))
        in
        match permission, required_alt with
        | Forced alt, _ | _, Some alt -> offer (Some alt) ""
        | (Normal | Retracing), None ->
          if controls_commander &&
             List.mem alternatives Free_if_commander ~equal:Dsl.Alt_cost.equal
          then offer (Some Free_if_commander) " [Free]";
          if not
               (List.exists alternatives ~f:(function
                 | Suspend { no_mana_cost = true; _ } -> true
                 | _ -> false))
          then offer None "";
          List.iter alternatives ~f:(function
            | Overload _ as alt -> offer (Some alt) " [Overload]"
            | Warp _ as alt when Zone.equal from_zone Hand -> offer (Some alt) " [Warp]"
            | Suspend _
            | Foretell _
            | Flashback _
            | Free_if_commander
            | Disguise _
            | Warp _
            | Bolas_citadel_life
            | For_mana _
            | Without_paying_mana_cost -> ()));
      offer_special ()
    in
    List.iter (Dsl.Card_def.cast_faces def (off_battlefield_face obj)) ~f:consider_face
  in
  (* A prepared copy lives in exile independently of the creature. The public
     action refers to its battlefield source, whose current controller can cast it. *)
  List.iter t.battlefield ~f:(fun id ->
    let obj = obj_exn t id in
    if obj.prepared && not obj.phased_out
       && Option.exists (Map.find eval id) ~f:(fun ev -> Seat.equal ev.controller seat) then
      Option.iter (prepared_spell t obj) ~f:(fun face ->
        if can_sorcery || Card.Oracle_card.is_instant_speed face.oracle
           || granted_keyword t ~eval seat obj face `Flash
        then
          List.iter (additional_options face.additional_costs) ~f:(fun (additional_costs, tag) ->
            List.iter
              (spell_choices ~base_sources t seat obj ~from_zone:Exile ~face ~alt_cost:None
                 ~additional_costs ~leave_open:[])
              ~f:(fun (target, (_, effective_mana_value)) ->
                let plan = Dsl.Cast_plan.create ~obj_id:id ~from_zone:Exile ~face
                    ~alt_cost:None ~additional_costs ~target in
                push (Action.Legal_choice.Cast_spell
                  { card_id = id; card_name = face.oracle.name ^ tag
                  ; from_command_zone = false; effective_mana_value; target })
                  (Int_cast_spell plan)))));
  List.iter p.command_zone ~f:(consider_spell ~from_zone:Command Normal);
  List.iter p.hand ~f:(consider_spell ~from_zone:Hand Normal);
  Option.iter (List.hd p.library) ~f:(fun id ->
    if not (List.is_empty (force top_access)) then (
      consider_spell ~from_zone:Library Normal id;
      consider_spell ~from_zone:Library (Forced Bolas_citadel_life) id));
  (* Grants with identical terms describe one way to cast, even if more
     than one source made it available. Flashback and retrace stay distinct. *)
  List.iter [ Zone.Exile; Graveyard ] ~f:(fun from_zone ->
    let in_zone = List.filter grants ~f:(fun g -> Zone.equal g.zone from_zone) in
    let terms (g : Play_permission.t) = g.free_cast, g.stack_exit, g.mode in
    let ways = List.map in_zone ~f:terms
      |> List.stable_dedup ~compare:[%compare: bool * Cr_object.stack_exit * Play_permission.mode]
    in
    if not (List.is_empty ways) then
      List.iter (cards_in from_zone) ~f:(fun id ->
        List.iter ways ~f:(fun ((free, _, mode) as way) ->
          let granted_by = List.filter in_zone ~f:(fun grant -> Poly.equal way (terms grant)) in
          let permission =
            match mode with
            | Foretold cost -> Forced (Foretell cost)
            | Flashback cost -> Forced (Flashback cost)
            | Normal | On_adventure -> if free then Forced Without_paying_mana_cost else Normal
          in
          consider_spell ~from_zone ~granted_by permission id)));
  List.iter p.graveyard ~f:(fun id ->
    let def = lookup_def t (off_battlefield_face (obj_exn t id)) in
    if List.mem def.extra_keywords Retrace ~equal:Cr_keyword.equal
    then consider_spell ~from_zone:Graveyard Retracing id;
    List.iter def.alt_costs ~f:(function
      | Flashback _ as alt -> consider_spell ~from_zone:Graveyard (Forced alt) id
      | _ -> ()));
  (* A single priority menu can include many tokens with the same
     activation. Collect live discounts once, retaining their selectors. *)
  let discounts =
    if not (has_activation_discount t ~eval)
    then lazy []
    else
      lazy
        (let rules = ref [] in
         iter_statics
           ~matches_static:(function Activation_cost_modifier _ -> true | _ -> false)
           t
           ~eval
           ~f:(fun ctx -> function
             | Activation_cost_modifier { filter; reduction; minimum } ->
               let reduction =
                 Int.max 0 (Eval_filter.quantity ctx ~controller:ctx.controller reduction)
               in
               rules := (ctx, filter, reduction, minimum) :: !rules
             | _ -> ());
         List.rev !rules)
  in
  let offer (obj : Cr_object.t) (ev : Evaluated_characteristics.t option) kind
      (ab : Dsl.Activated_ability_def.t) =
    let id = obj.id in
    let ab =
      match ev, kind with
      | None, _ -> ab
      | _, Turn_face_up when not t.legacy_pre_track_b_rules -> ab
      | Some _, _ when ab.cost.mana.generic = 0 || List.is_empty (force discounts) -> ab
      | Some source, _ ->
        let mana =
          List.fold (force discounts) ~init:ab.cost.mana ~f:(fun mana (ctx, filter, reduction, minimum) ->
            if Eval_filter.matches ctx filter obj source then
              Cr_mana_cost.reduce_generic mana (Int.min reduction (Cr_mana_cost.mana_value mana - minimum))
            else mana)
        in
        { ab with cost = { ab.cost with mana } }
    in
    let sick = Option.exists ev ~f:(summoning_sick obj) in
    let times_used =
      match kind with
      | Printed index -> List.count obj.used_abilities ~f:(Int.equal index)
      | Granted | Cycling | Channel | Turn_face_up -> 0
    in
    let used =
      if Option.exists ev ~f:(fun ev -> ev.is_planeswalker)
         || (match ab.body with Core (Add_mana { mana = Split _; _ }) -> true | _ -> false)
      then obj.activated_this_turn > 0
      else times_used > 0
    in
    let boast = Dsl.Activated_ability_def.equal_timing ab.timing Boast in
    if Zone.equal ab.from_zone obj.zone && (boast || not ab.once_per_turn || not used)
    then (
      let timing_ok =
        match ab.timing with
        | Instant_speed -> true
        | Sorcery_speed -> can_sorcery
        | Opponent_turn_only -> not (Seat.equal seat t.active_seat)
        | Your_turn_only -> Seat.equal seat t.active_seat
        | Boast ->
          let limit = if Seat.equal seat t.active_seat && has_active_static t ~controller:seat
            (Dsl.Static_def.equal (Special Boast_twice)) then 2 else 1 in
          obj.attacked_this_turn && times_used < limit
      in
      let options_ok () =
        match activation_options t seat obj ab with
        | None -> true
        | Some (n, _, options) -> List.length options >= n
      in
      let ctx = lazy (filter_context ~source:obj t ~eval ~controller:seat) in
      let value q = Eval_filter.quantity (Lazy.force ctx) ~controller:seat q in
      let requires_ok =
        match ab.cost.requires with
        | Always -> true
        | cond -> static_condition (Lazy.force ctx) ~value cond
      in
      let condition_ok =
        requires_ok
        && (not ab.cost.untap_self || (obj.tapped && not sick))
        && Option.value_map ab.cost.tap_attached ~default:true ~f:(fun filter ->
          Option.exists obj.attached_to ~f:(fun tid ->
            let card = obj_exn t tid in
            not card.tapped && Option.exists (Map.find eval tid)
              ~f:(fun ev -> Eval_filter.matches (Lazy.force ctx) filter card ev)))
        && match ab.body with
           | Core (Add_mana { mana = Split _; amount; _ }) -> value amount > 0
           | _ -> true
      in
      if timing_ok && activation_resources_available obj ab ~sick && condition_ok && options_ok ()
      then (
        List.iter (activation_choices ~base_sources t seat obj ab) ~f:(fun (target, choices) ->
          let display_label =
            match ab.body with
            | Core (Add_mana { mana = Split (a, b); amount; _ }) ->
              sprintf "Add %d mana ({%s}/{%s})" (value amount) (Card.Color.to_symbol a) (Card.Color.to_symbol b)
            | _ -> ab.label
          in
          let display_label =
            match target with
            | Some (Permanent gid) when Zone.equal (obj_exn t gid).zone Graveyard ->
              display_label ^ " — " ^ Cr_object.physical_name (obj_exn t gid)
            | None when Dsl.Effect.equal ab.body (Core (Attach_self `Reconfigure)) -> "Unattach {2}{U}"
            | _ -> display_label
          in
          push
            (Cast_spell
               { card_id = projected_id t ~viewer:(Some seat) id
               ; card_name = sprintf "Activate: %s — %s" (Cr_object.name obj) display_label
               ; from_command_zone = false
               ; effective_mana_value =
                   maximum_mana_value ab.cost.mana ~reduction:0 choices
               ; target
               })
            (Int_activate_ability
               { obj_id = id; kind; ability = ab
               ; targets = Dsl.Bound_targets.for_ability ab.body target; chosen_x = None }))))
  in
  List.iter p.graveyard ~f:(fun id ->
    let obj = obj_exn t id in
    List.iteri (lookup_def t (off_battlefield_face obj)).activated ~f:(fun i -> offer obj None (Printed i)));
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when not obj.phased_out && Seat.equal ev.controller seat ->
      (* CR 708.2 / 116.2b: Turning a disguised permanent face up is a special action,
         not an activated ability — activation-only restrictions (e.g. Hold for
         Questioning) do not suppress it, while genuine ability loss (Darksteel
         Mutation / Imprisoned in the Moon) still does. Legacy pre-Track-B replay
         preserves historical activation-restriction suppression (Review #13 P1 #2). *)
      let turn_up_allowed =
        (not t.legacy_pre_track_b_rules)
        || not (Evaluated_characteristics.restricted ev Activate)
      in
      if obj.face_down && (not ev.abilities_removed) && turn_up_allowed
      then (
        match turn_up_rules t obj with
        | Disguisable { turn_up_cost; _ } ->
          offer obj (Some ev) Turn_face_up (Dsl.turn_face_up turn_up_cost)
        | Single | Split _ | Modal_spell _ | Adventure _ | Prepare _ | Modal_land _
        | Transforming _ -> ());
      if not (Evaluated_characteristics.restricted ev Activate)
      then (
        let abilities = if obj.face_down then [] else (active_rules t ev).activated in
        if not ev.abilities_removed
        then List.iteri abilities ~f:(fun i -> offer obj (Some ev) (Printed i));
        List.filter_map ev.granted_abilities ~f:Dsl.granted_activation
        |> List.stable_dedup ~compare:Dsl.Activated_ability_def.compare
        |> List.iter ~f:(fun ab ->
          if not (List.mem abilities ab ~equal:Dsl.Activated_ability_def.equal)
          then offer obj (Some ev) Granted ab))
    | _ -> ());
  List.iter p.hand ~f:(fun id ->
    let obj = obj_exn t id in
    let def = lookup_def t (off_battlefield_face obj) in
    let offer_hand_ability kind label mana body =
      let ability : Dsl.Activated_ability_def.t =
        { label
        ; cost = { Dsl.Activation_cost.empty with mana }
        ; timing = Instant_speed
        ; once_per_turn = false
        ; resolution_text = None
        ; from_zone = Hand
        ; body
        }
      in
      List.iter (activation_choices ~base_sources t seat obj ability) ~f:(fun (target, choices) ->
          push
            (Cast_spell
               { card_id = id
               ; card_name = Cr_object.physical_name obj ^ " [" ^ label ^ "]"
               ; from_command_zone = false
               ; effective_mana_value = maximum_mana_value mana ~reduction:0 choices
               ; target
               })
            (Int_activate_ability
               { obj_id = id; kind; ability
               ; targets = Dsl.Bound_targets.for_ability body target; chosen_x = None }))
    in
    Option.iter def.cycling ~f:(fun mana -> offer_hand_ability Cycling "Cycling" mana (Core (Draw (Controller, Const 1))));
    Option.iter def.channel ~f:(fun (cost, body) ->
      let mana =
        let ctx = filter_context t ~eval ~source:obj ~controller:seat in
        List.fold def.statics ~init:cost ~f:(fun mana -> function
          | Channel_reduction amount ->
            Cr_mana_cost.reduce_generic mana
              (Eval_filter.quantity ctx ~controller:seat amount)
          | _ -> mana)
      in
      offer_hand_ability Channel "Channel" mana body));
  (Action.Legal_choice.Pass, Int_pass) :: List.rev !out
;;

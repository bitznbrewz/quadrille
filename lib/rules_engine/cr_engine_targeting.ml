open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
module Dsl = Cr_card_dsl

(* ========================================================================= *)
(* Cost Computation & Target Enumeration *)
(* ========================================================================= *)

let artifact_or_colorless t (face : Dsl.Face_def.selected) =
  face_has_type t face.oracle Artifact
  || not (List.exists Card.Color.all ~f:(Cr_mana_cost.has_color face.printed))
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
         Dsl.Static_def.Liesa_commander_life_tax
         ~equal:Dsl.Static_def.equal
  in
  let cmd_tax_mana =
    if from_command_zone && not is_liesa_life_tax
    then (player t seat).commander_casts * 2
    else 0
  in
  (* CR 119.4, 903.8. Liesa requires a separate two-life payment
     for every earlier cast, although affordability uses their sum. *)
  let life_payments =
    if is_liesa_life_tax then List.init (player t seat).commander_casts ~f:(fun _ -> 2)
    else []
  in
  (* Spell colors come from the printed cost regardless of the chosen alternative. *)
  let printed = face.printed in
  let raw_cost =
    let base = Option.value_map alt_cost ~default:printed ~f:Dsl.Alt_cost.mana in
    List.fold additional_costs ~init:base ~f:(fun cost -> function
      | Offspring extra -> Cr_mana_cost.add cost extra
      | Pay_life_or_discard _ | Pay_x_life | Retrace_discard_land -> cost)
  in
  let tax = ref cmd_tax_mana in
  (* Apply static cost reductions *)
  let reduction = ref 0 in
  let is_inst_or_sorc =
    List.mem face.oracle.types Instant ~equal:Card.Card_type.equal
    || List.mem face.oracle.types Sorcery ~equal:Card.Card_type.equal
  in
  let has_color = Cr_mana_cost.has_color printed in
  let is_creature = Card.Oracle_card.is_creature face.oracle in
  let own_artifacts =
    Map.count eval ~f:(fun ev ->
      Seat.equal ev.controller seat && Evaluated_characteristics.is_artifact ev)
  in
  (* Self-cost reductions *)
  if List.mem def.extra_keywords Affinity_for_artifacts ~equal:Cr_keyword.equal
  then reduction := !reduction + own_artifacts;
  List.iter def.statics ~f:(function
    | Cost_reduction_creature_count ->
      reduction := !reduction + Map.count eval ~f:Evaluated_characteristics.is_creature
    | Cost_reduction_own_power ->
      let power =
        Map.fold eval ~init:0 ~f:(fun ~key:_ ~data:ev acc ->
          if Seat.equal ev.controller seat && Evaluated_characteristics.is_creature ev
          then acc + Evaluated_characteristics.effective_power ev
          else acc)
      in
      reduction := !reduction + Int.max 0 power
    | Cost_reduction_attacking_creatures ->
      reduction := !reduction + List.length t.combat.attacks
    | Cost_reduction_opp_noncombat_damage ->
      reduction := !reduction + (player t seat).noncombat_damage_dealt_to_opps_this_turn
    | Cost_reduction_noncreature_artifacts_mv ->
      let total_mv =
        Map.fold eval ~init:0 ~f:(fun ~key:_ ~data:ev acc ->
          if Seat.equal ev.controller seat
             && Evaluated_characteristics.is_artifact ev
             && not (Evaluated_characteristics.is_creature ev)
          then acc + ev.mana_value
          else acc)
      in
      reduction := !reduction + total_mv
    | _ -> ());
  (* CR 601.2f. Increases apply before discounts, including on alternative costs. *)
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some perm, Some ev when not perm.phased_out && not ev.abilities_removed ->
      let own = Seat.equal ev.controller seat in
      List.iter (active_rules t ev).statics ~f:(function
        | Opponent_spell_tax n when not own -> tax := !tax + n
        | _ when not own -> ()
        | Reduce_by_opponents_draws ->
          reduction := !reduction + List.sum (module Int) (opponents_in_game t seat)
            ~f:(fun s -> (player t s).cards_drawn_this_turn)
        | Cost_reduction_power_four_or_more n
          when is_creature && power_outside_battlefield t ~controller:seat
                 ~casting_from_hand:(Zone.equal obj.zone Hand) face.oracle >= 4 ->
          reduction := !reduction + n
        | Cost_reduction_instants_sorceries n when is_inst_or_sorc ->
          reduction := !reduction + n
        | Cost_reduction_white n when has_color W -> reduction := !reduction + n
        | Grant_affinity_to_creatures when is_creature || def.is_planeswalker ->
          reduction := !reduction + own_artifacts
        | Cost_reduction { card_types; colors; amount } ->
          let type_ok =
            List.is_empty card_types
            || List.exists card_types ~f:(fun ct ->
                 List.mem face.oracle.types ct ~equal:Card.Card_type.equal)
          in
          let color_ok =
            List.is_empty colors
            || List.exists colors ~f:has_color
          in
          if type_ok && color_ok then reduction := !reduction + Int.max 0 amount
        | _ -> ())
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
  if p.teferis_protection_active then 0 else Int.max 0 p.life
;;

(* Costs during a resolution use the same life budget as casting.
   Offer and execution must agree even when the mana itself costs life. *)
let solve_mana_cost ?sources t seat cost =
  let p = player t seat in
  let sources = Option.value_or_thunk sources ~default:(fun () -> untapped_mana_sources t seat) in
  Cr_mana.solve_payment ~pool:p.mana_pool ~sources ~cost
    ~life_available:(payable_life p) ~damage_loss:(mana_damage_loss t seat)
    ~krrik_active:(has_active_static t ~controller:seat (function Krrik_phyrexian_black -> true | _ -> false))
    ()
;;

let trigger_payment_cost = function
  | Dsl.Trigger_payment.Affected_player_may_pay_to_prevent tax
  | Controller_may_pay_to_resolve tax -> Cr_mana_cost.make ~generic:tax []
  | Controller_may_pay_hybrid_to_resolve (c1, c2) ->
    Cr_mana_cost.make ~hybrid:[ c1, c2 ] []
;;

let spell_payment_inputs ?delve_options t seat (obj : Cr_object.t) ~(face : Dsl.Face_def.selected) =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let def = lookup_def t face.oracle in
  let krrik_active =
    has_active_static t ~controller:seat (function
      | Krrik_phyrexian_black -> true
      | _ -> false)
  in
  let delve_cards =
    if List.mem def.extra_keywords Delve ~equal:Cr_keyword.equal
    then List.filter (Option.value delve_options ~default:p.graveyard) ~f:(fun id ->
      not (Ids.Card_instance_id.equal id obj.id))
    else []
  in
  let has_improvise =
    List.mem def.extra_keywords Improvise ~equal:Cr_keyword.equal
    || ((not (face_has_type t face.oracle Artifact))
        && has_active_static t ~controller:seat (function
          | Grant_improvise_to_nonartifacts -> true
          | _ -> false))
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

let solve_spell_payment ?delve_options t seat (obj : Cr_object.t) ~face ~cost ~extra_life ~leave_open =
  let p = player t seat in
  let krrik_active, delve_cards, improvise_artifacts, convoke_creatures =
    spell_payment_inputs ?delve_options t seat obj ~face
  in
  Cr_mana.solve_payment
    ~pool:p.mana_pool
    ~sources:(untapped_mana_sources t seat)
    ~cost
    ~leave_open
    ~life_available:(payable_life p) ~life_due:extra_life ~damage_loss:(mana_damage_loss t seat)
    ~krrik_active
    ~delve_cards
    ~improvise_artifacts
    ~convoke_creatures
    ()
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

type additional_payment =
  { retrace_lands : Ids.Card_instance_id.t list option
  ; discardable : Ids.Card_instance_id.t list
  ; life_or_discard : int option
  ; required_life : int
  ; pay_x_life : bool
  }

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
    | Offspring _ | Pay_x_life | Retrace_discard_land -> None) in
  let required_life =
    if List.length discardable <= Bool.to_int (Option.is_some retrace_lands)
    then Option.value life_or_discard ~default:0 else 0
  in
  { retrace_lands; discardable; life_or_discard; required_life; pay_x_life = includes Pay_x_life }
;;

let additional_payment t seat (plan : Dsl.Cast_plan.t) =
  additional_payment_for t seat ~obj_id:plan.obj_id ~additional_costs:plan.additional_costs
;;

let spell_payments t seat obj ~(face : Dsl.Face_def.selected)
    ~cost:{ mana; life_payments; reduction } ~extra ~leave_open =
  let p = player t seat in
  if Option.exists extra.retrace_lands ~f:List.is_empty then None
  else (
    let life_due = List.sum (module Int) life_payments ~f:Fn.id + extra.required_life in
    let sources = untapped_mana_sources t seat in
    let damage_loss = mana_damage_loss t seat in
    let life_available = payable_life p in
    let upper =
      if mana.x_count > 0
      then (
        let krrik_active, delve_cards, improvise_artifacts, convoke_creatures =
          spell_payment_inputs t seat obj ~face
        in
        Some (Cr_mana.max_affordable_x ~pool:p.mana_pool ~sources ~cost:mana ~reduction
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
      Option.is_some (solve_spell_payment t seat obj ~face ~cost ~extra_life ~leave_open)
    in
    x_choices t seat ~sources ~upper ~can_pay)
;;

(* CR 601.2a–c. The card will have left its old zone by the time the
   player announces targets. This applies to every mode of a graveyard cast. *)
let legal_modes t ~caster ~is_instant ~obj_id ?x modes =
  List.filter modes ~f:(fun (_, body) ->
    let spec = Dsl.Effect.target body in
    not (List.is_empty (enumerate_targets_for_spec t ~caster ~is_instant ~exclude_id:obj_id ?x spec)))
;;

type top_permissions =
  { play_land : bool
  ; cast_normally : bool
  ; cast_artifacts_or_colorless : bool
  ; cast_for_life : bool
  }

let top_permissions t seat =
  let eval = evaluate_battlefield t in
  let has_citadel =
    has_active_static t ~controller:seat (function
      | Play_from_top_life -> true
      | _ -> false)
  in
  let has_attached_chip =
    List.exists t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev
        when (not o.phased_out)
             && (not ev.abilities_removed)
             && Seat.equal ev.controller seat
             && Option.is_some o.attached_to ->
        List.mem
          (active_rules t ev).statics
          Play_from_top_when_attached
          ~equal:Dsl.Static_def.equal
      | _ -> false)
  in
  let has_forge =
    has_active_static t ~controller:seat (function
      | Play_artifacts_colorless_from_top -> true
      | _ -> false)
  in
  { play_land = has_attached_chip || has_citadel
  ; cast_normally = has_attached_chip
  ; cast_artifacts_or_colorless = has_forge
  ; cast_for_life = has_citadel
  }
;;

(* CR 601.2g–h, 602.2b. Mana abilities precede payment. Protect each
   resource still needed for the activation, without blocking unrelated
   abilities on the same permanent. *)
let activation_sources ?(reserved = []) t seat (obj : Cr_object.t) (ab : Dsl.Activated_ability_def.t) =
  let cost = ab.cost in
  let assume_tapped =
    if cost.tap_self then Ids.Card_instance_id.Set.singleton obj.id else Ids.Card_instance_id.Set.empty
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
  List.filter_map (untapped_mana_sources ~assume_tapped t seat) ~f:(fun source ->
    if not (List.mem reserved source.source_id ~equal:Ids.Card_instance_id.equal)
    then Some source
    else (
      let modes = List.filter_map source.modes ~f:(function
        | Produce_choice { sacrifice_self = true; _ } -> None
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

let solve_activation ?reserved t seat (obj : Cr_object.t) (ab : Dsl.Activated_ability_def.t) ~chosen_x =
  let p = player t seat in
  let sources = activation_sources ?reserved t seat obj ab in
  let life_due = activation_life_cost p ab in
  Cr_mana.solve_payment ~pool:p.mana_pool ~sources
    ~cost:(mana_at ab.cost.mana ~chosen_x ~reduction:0) ~life_available:(payable_life p) ~life_due ~damage_loss:(mana_damage_loss t seat)
    ~krrik_active:(has_active_static t ~controller:seat (function Krrik_phyrexian_black -> true | _ -> false))
    ()
;;

let activation_payments t seat obj (ab : Dsl.Activated_ability_def.t) =
  let p = player t seat in
  let sources = activation_sources t seat obj ab in
  let upper =
    if ab.cost.mana.x_count = 0 then None
    else Some (Cr_mana.max_affordable_x ~pool:p.mana_pool ~sources ~cost:ab.cost.mana
      ~life_available:(payable_life p) ~life_due:(activation_life_cost p ab)
      ~damage_loss:(mana_damage_loss t seat)
      ~krrik_active:(has_active_static t ~controller:seat (Dsl.Static_def.equal Krrik_phyrexian_black))
      ())
  in
  let can_pay chosen_x = Option.is_some (solve_activation t seat obj ab ~chosen_x) in
  x_choices t seat ~sources ~upper ~can_pay
;;

let crew_power t id =
  let ev = Map.find_exn (evaluate_battlefield t) id in
  (* CR 111.3, 702.122a. Only the ability changes the crew contribution. *)
  let bonus = if Evaluated_characteristics.has_keyword ev Crew_power_plus_two then 2 else 0 in
  Evaluated_characteristics.effective_power ev + bonus
;;

let donation_rule = function
  | `Trader -> (`Player Player_rel.Any)
  | `Zedruu | `Defector | `Stiltzkin | `Yes_man -> (`Player Player_rel.Opponent)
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
  let label id = sprintf "%s (#%d)" (Cr_object.name (obj_exn t id)) (Ids.Card_instance_id.to_int id) in
  let mana id sym = Pay_mana_mode (Some id, seat, sym) in
  match ab.body with
  | Activate_donation (kind, _) ->
    let recipients = enumerate_targets_for_spec t ~caster:seat (donation_rule kind) in
    Some (1, 1, List.filter_map recipients ~f:(function
      | Some (Player s) -> Some (Seat.to_string s, Choose_recipient s)
      | _ -> None))
  | Give_colorless ->
    Some (1, 1, List.filter_map (all_seats t) ~f:(fun s ->
      Option.some_if (player t s).alive (Seat.to_string s, Pay_mana_mode (None, s, Colorless))))
  | Tap_artifact_for_blue | Tap_other_for_colorless | Tap_creature_for_color ->
    let ids = own (fun id ev ->
      untapped id &&
      match ab.body with
      | Tap_artifact_for_blue -> Evaluated_characteristics.is_artifact ev
      | Tap_other_for_colorless ->
        other id && (Evaluated_characteristics.is_creature ev || Evaluated_characteristics.is_artifact ev)
      | _ -> other id && Evaluated_characteristics.is_creature ev)
    in
    Some (1, 1, List.concat_map ids ~f:(fun id ->
      match ab.body with
      | Tap_artifact_for_blue -> [ label id, mana id (Color U) ]
      | Tap_other_for_colorless -> [ label id, mana id Colorless ]
      | _ -> List.map Card.Color.all ~f:(fun c ->
          sprintf "%s — {%s}" (label id) (Card.Color.to_symbol c), mana id (Color c))))
  | Crew required ->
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
      ; Option.bind c.sacrifice_matching ~f:(fun filter ->
          let ctx = filter_context t ~eval ~controller:seat ~source:obj in
          sacrifice 1 (fun id ev -> Eval_filter.matches ctx filter (obj_exn t id) ev))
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
      if List.length ordered < n then []
      else if c.mana.x_count > 0 || Cr_mana_cost.equal c.mana Cr_mana_cost.zero
         || Option.is_some (solve_activation ~reserved:(List.take ordered n) t seat obj ab ~chosen_x:None)
      then ordered
      else (
        (* An arbitrary mana plan may consume too many candidates, even
           with a valid alternative. Such a plan must change at least one
           of those sacrifices. Try protecting each distinct mode set,
           sharing work across interchangeable sources such as Treasures. *)
        let profiles = lazy (
          activation_sources t seat obj ab
          |> List.map ~f:(fun source ->
            let losses = List.filter_map source.modes ~f:(function
              | Produce_choice { self_damage; _ } when self_damage > 0 ->
                Some (mana_damage_loss t seat source.source_id self_damage)
              | _ -> None)
            in
            source.source_id, (source.modes, losses))
          |> Ids.Card_instance_id.Map.of_alist_exn)
        in
        let seen = Hash_set.Poly.create () in
        let rec search reserved =
          let key = List.sort reserved ~compare:Ids.Card_instance_id.compare in
          if Hash_set.mem seen key then None
          else (
            Hash_set.add seen key;
            Option.bind (solve_activation ~reserved t seat obj ab ~chosen_x:None) ~f:(fun plan ->
              let spent, available = List.partition_tf ordered ~f:(fun id ->
                List.exists plan.activations ~f:(fun act ->
                  act.sacrifice_self && Ids.Card_instance_id.equal id act.source_id))
              in
              if List.length available >= n then Some (available @ spent)
              else (
                let profile id = Map.find_exn (force profiles) id in
                List.stable_dedup spent ~compare:(fun a b ->
                  [%compare: Cr_mana.Mana_mode.t list * int list] (profile a) (profile b))
                |> List.find_map ~f:(fun id -> search (id :: reserved)))))
        in
        Option.value (search []) ~default:[])
    in
    let p = player t seat in
    let groups = List.filter_opt
      [ Option.map (List.hd sacrifices) ~f:(fun (n, ids) -> "Sacrifice", n, reserve n ids)
      ; Option.some_if c.discard_card ("Discard", 1, p.hand)
      ; Option.some_if (c.exile_gy_cards > 0) ("Exile", c.exile_gy_cards, p.graveyard)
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
  | Triggered { eff = Oath_land; affected_seat; _ }, _ ->
    Option.value_map affected_seat ~default:[] ~f:(fun upkeep ->
      oath_targets t ~controller:item.controller ~upkeep)
  | Triggered { eff = Grasp_of_fate_etb; _ }, Some (Permanent first) ->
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
  let legal spec = enumerate_targets_for_spec t ~caster ~is_instant ~exclude_id:obj_id ?x spec in
  let spec = Dsl.Spell.target spell in
  match Dsl.Spell.body spell with
  | Modal { modes; min_choices; _ } when
      List.length (legal_modes t ~caster ~is_instant ~obj_id ?x modes) < min_choices -> []
  | Donate_target_to_opponent when List.is_empty (legal (`Player Player_rel.Opponent)) -> []
  | Exchange_control_targets _ ->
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

let activation_choices t seat (obj : Cr_object.t) (ability : Dsl.Activated_ability_def.t) =
  let eff = ability.body in
  let spec = Dsl.Effect.target eff in
  let targets x =
    let targets = enumerate_targets_for_spec t ~caster:seat ~source:obj ?x spec in
    match eff with
    | Up_to_one_target _ -> None :: targets
    | Reconfigure_toggle when Option.is_some obj.attached_to -> None :: targets
    | _ -> targets
  in
  target_choices ~uses_x:(Target_spec.uses_x spec) ~targets
    ~payments:(fun () -> activation_payments t seat obj ability)
;;

let activation_x_choices t seat (plan : activation_plan) =
  List.Assoc.find (activation_choices t seat (obj_exn t plan.obj_id) plan.ability)
    (Dsl.Bound_targets.primary plan.targets) ~equal:(Option.equal Action.Target.equal)
;;

let spell_choices t seat (obj : Cr_object.t) ~from_zone ~face ~alt_cost ~additional_costs ~leave_open =
  let spell = Dsl.Cast_plan.spell face alt_cost in
  let uses_x =
    match Dsl.Spell.body spell with
    | Modal { modes; _ } ->
      List.exists modes ~f:(fun (_, body) -> Target_spec.uses_x (Dsl.Effect.target body))
    | _ -> Target_spec.uses_x (Dsl.Spell.target spell)
  in
  let cost = lazy (cost_for_face t seat obj ~from_zone ~face ~alt_cost ~additional_costs) in
  let payments () =
    let extra = additional_payment_for t seat ~obj_id:obj.id ~additional_costs in
    spell_payments t seat obj ~face ~cost:(force cost) ~extra ~leave_open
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
  let optional, required = List.partition_tf costs ~f:(function
    | Dsl.Additional_cost.Offspring _ -> true
    | Pay_life_or_discard _ | Pay_x_life | Retrace_discard_land -> false)
  in
  match optional with
  | [] -> [ required, "" ]
  | _ -> [ required, ""; costs, " [Offspring]" ]
;;

let legal_priority_choices_with_internal t seat
  : (Action.Legal_choice.t * internal_action) list
  =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let can_sorcery =
    Seat.equal seat t.active_seat && Phase.is_main t.phase && List.is_empty t.stack
  in
  let has_liberator =
    has_active_static t ~controller:seat (function
      | Grant_flash_to_artifacts_colorless -> true
      | _ -> false)
  in
  let controls_commander =
    List.exists t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev ->
        (not o.phased_out) && o.is_commander && Seat.equal ev.controller seat
      | _ -> false)
  in
  let out = ref [] in
  let push choice internal = out := (choice, internal) :: !out in
  let top_access = lazy (top_permissions t seat) in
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
      if Card.Oracle_card.is_land (off_battlefield_face obj)
      then
        push
          (Action.Legal_choice.Play_land { card_id = id; card_name = Cr_object.physical_name obj })
          (Int_play_land { obj_id = id; from_zone; back_land = None });
      Option.iter (Dsl.Face_def.back_land def.faces) ~f:(fun mdfc ->
        push
          (Action.Legal_choice.Play_land
             { card_id = id
             ; card_name =
                 sprintf "%s // %s [Land]" (Dsl.front_face_name (Cr_object.physical_name obj)) mdfc.name
             })
          (Int_play_land { obj_id = id; from_zone; back_land = Some mdfc }))
    in
    List.iter p.hand ~f:(consider_land Hand);
    (match p.library with
     | top_id :: _ ->
       if (force top_access).play_land then consider_land Library top_id
     | [] -> ());
    List.iter p.exile ~f:(fun id ->
      let obj = obj_exn t id in
      match obj.exiled_playable_by with
      | Some (s, _) when Seat.equal s seat ->
        consider_land Exile id
      | _ -> ()));
  (* 2. Casting spells from Command Zone, Hand, Top of Library, Graveyard
     (Flashback/Retrace/Emry), Impulse Exile *)
  let consider_spell ~(from_zone : Zone.t) permission id =
    let obj = obj_exn t id in
    let def = lookup_def t (off_battlefield_face obj) in
    let zone_tag =
      match permission, from_zone with
      | Forced Bolas_citadel_life, _ -> " [Citadel]"
      | Forced (Flashback _), _ -> " [Flashback]"
      | Retracing, _ -> " [Retrace]"
      | _, Library -> " [Top]"
      | _, Exile -> " [Exile]"
      | _, Graveyard -> " [GY]"
      | _ -> ""
    in
    let consider_face ((face : Dsl.Face_def.selected), required_alt) =
      let timing_ok =
        can_sorcery
        || has_active_static t ~controller:seat (Dsl.Static_def.equal Grant_flash)
        || Card.Oracle_card.is_instant_speed face.oracle
        || List.mem (lookup_def t face.oracle).extra_keywords Flash ~equal:Cr_keyword.equal
        || (has_liberator && artifact_or_colorless t face)
      in
      let permitted =
        match permission, from_zone with
        | Forced _, _ -> Option.is_none required_alt
        | Normal, Library ->
          let access = force top_access in
          access.cast_normally
          || (access.cast_artifacts_or_colorless && artifact_or_colorless t face)
        | _ -> true
      in
      if permitted && timing_ok && not (Card.Oracle_card.is_land face.oracle)
      then (
        let face_tag, costs, alternatives =
          match face.kind with
          | Primary -> "", def.additional_costs, def.alt_costs
          | Split_half | Mdfc_back -> " [" ^ face.oracle.name ^ "]", [], []
          | Face_down_disguise -> " [Disguise]", [], []
        in
        let costs = match permission with
          | Retracing -> Dsl.Additional_cost.Retrace_discard_land :: costs
          | Normal | Forced _ -> costs
        in
        let offer alt_cost tag =
          List.iter (additional_options costs) ~f:(fun (additional_costs, extra_tag) ->
            let choices =
              spell_choices t seat obj ~from_zone ~face ~alt_cost ~additional_costs ~leave_open:[]
            in
            List.iter choices ~f:(fun (target, (_, effective_mana_value)) ->
              let plan =
                Dsl.Cast_plan.create ~obj_id:id ~from_zone ~face ~alt_cost ~additional_costs ~target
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
          offer None "";
          List.iter alternatives ~f:(function
            | Overload _ as alt -> offer (Some alt) " [Overload]"
            | Warp _ as alt when Zone.equal from_zone Hand -> offer (Some alt) " [Warp]"
            | Flashback _ | Free_if_commander | Disguise _ | Warp _
            | Bolas_citadel_life | Without_paying_mana_cost -> ()))
    in
    List.iter (Dsl.Card_def.cast_faces def (off_battlefield_face obj)) ~f:consider_face
  in
  List.iter p.command_zone ~f:(consider_spell ~from_zone:Command Normal);
  List.iter p.hand ~f:(consider_spell ~from_zone:Hand Normal);
  (match p.library with
   | top_id :: _ ->
     let permissions = force top_access in
     if permissions.cast_normally || permissions.cast_artifacts_or_colorless then
       consider_spell ~from_zone:Library Normal top_id;
     if permissions.cast_for_life then
       consider_spell ~from_zone:Library (Forced Bolas_citadel_life) top_id
   | [] -> ());
  List.iter p.exile ~f:(fun id ->
    let obj = obj_exn t id in
    match obj.exiled_playable_by with
    | Some (s, _) when Seat.equal s seat ->
      let permission =
        if Option.equal Cr_object.equal_designation obj.designation (Some Free_play)
        then Forced Without_paying_mana_cost else Normal
      in
      consider_spell ~from_zone:Exile permission id
    | _ -> ());
  if p.great_work_access then
    List.iter (all_seats t) ~f:(fun s ->
      List.iter (player t s).graveyard ~f:(fun id ->
        let types = (characteristics t (obj_exn t id)).types in
        if List.mem types Instant ~equal:Card.Card_type.equal || List.mem types Sorcery ~equal:Card.Card_type.equal
        then consider_spell ~from_zone:Graveyard Normal id));
  List.iter p.graveyard ~f:(fun id ->
    let def = lookup_def t (off_battlefield_face (obj_exn t id)) in
    if List.mem def.extra_keywords Retrace ~equal:Cr_keyword.equal
    then consider_spell ~from_zone:Graveyard Retracing id;
    List.iter def.alt_costs ~f:(function
      | Flashback _ as alt -> consider_spell ~from_zone:Graveyard (Forced alt) id
      | _ -> ());
    if Set.mem p.emry_castable_artifacts id
    then consider_spell ~from_zone:Graveyard Normal id);
  let offer (obj : Cr_object.t) (ev : Evaluated_characteristics.t option) kind
      (ab : Dsl.Activated_ability_def.t) =
    let id = obj.id in
    let sick = Option.exists ev ~f:(summoning_sick obj) in
    let times_used =
      match kind with
      | Printed index -> List.count obj.used_abilities ~f:(Int.equal index)
      | Granted | Cycling | Channel -> 0
    in
    let used =
      if Option.exists ev ~f:(fun ev -> ev.is_planeswalker) || Dsl.Effect.equal ab.body Vivi_add_mana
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
            (Dsl.Static_def.equal Boast_twice) then 2 else 1 in
          obj.attacked_this_turn && times_used < limit
      in
      let options_ok =
        match activation_options t seat obj ab with
        | None -> true
        | Some (n, _, options) -> List.length options >= n
      in
      let power = Option.value_map ev ~default:0 ~f:Evaluated_characteristics.effective_power in
      let condition_ok =
        match ab.body with
        | Transform_urabrask -> p.instants_sorceries_cast >= 3
        | Vivi_add_mana -> power > 0
        | Tap_enchanted_to_untap ->
          Option.exists obj.attached_to ~f:(fun tid ->
            not (obj_exn t tid).tapped &&
            Option.exists (Map.find eval tid) ~f:(fun e -> List.mem e.colors W ~equal:Card.Color.equal))
        | Mantle_pump -> obj.tapped && not sick
        | _ -> true
      in
      if timing_ok && activation_resources_available obj ab ~sick && options_ok && condition_ok
      then (
        List.iter (activation_choices t seat obj ab) ~f:(fun (target, choices) ->
          let display_label =
            match ab.body with
            | Dsl.Effect.Vivi_add_mana -> sprintf "Add %d mana ({U}/{R})" power
            | _ -> ab.label
          in
          let display_label =
            match target with
            | Some (Permanent gid) when Zone.equal (obj_exn t gid).zone Graveyard ->
              display_label ^ " — " ^ Cr_object.physical_name (obj_exn t gid)
            | None when Dsl.Effect.equal ab.body Reconfigure_toggle -> "Unattach {2}{U}"
            | _ -> display_label
          in
          push
            (Cast_spell
               { card_id = id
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
      let abilities =
        if obj.face_down then (
          match turn_up_rules t obj with
          | Disguisable { turn_up_cost; _ } -> [ Dsl.turn_face_up turn_up_cost ]
          | Single | Split _ | Modal_spell _ | Modal_land _ -> [])
        else (active_rules t ev).activated
      in
      if not ev.abilities_removed then List.iteri abilities ~f:(fun i -> offer obj (Some ev) (Printed i));
      if ev.can_switch_pt then offer obj (Some ev) Granted Dsl.fumarole_switch;
      if ev.free_equip && not (List.mem abilities Dsl.free_equip ~equal:Dsl.Activated_ability_def.equal)
      then offer obj (Some ev) Granted Dsl.free_equip;
      if obj.tapped && Evaluated_characteristics.is_creature ev && ev.mantle_pump
      then offer obj (Some ev) Granted Dsl.mantle_pump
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
        ; from_zone = Hand
        ; body
        }
      in
      List.iter (activation_choices t seat obj ability) ~f:(fun (target, choices) ->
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
    Option.iter def.cycling ~f:(fun mana -> offer_hand_ability Cycling "Cycling" mana (Draw 1));
    Option.iter def.channel ~f:(fun (cost, body) ->
      let mana =
        let ctx = filter_context t ~eval ~source:obj ~controller:seat in
        List.fold def.statics ~init:cost ~f:(fun mana -> function
          | Channel_reduction filter ->
            Cr_mana_cost.reduce_generic mana
              (Eval_filter.quantity ctx ~controller:seat (Count_objects filter))
          | _ -> mana)
      in
      offer_hand_ability Channel "Channel" mana body));
  (Action.Legal_choice.Pass, Int_pass) :: List.rev !out
;;

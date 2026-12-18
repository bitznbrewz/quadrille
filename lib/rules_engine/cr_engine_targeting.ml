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

let effective_spell_cost t seat (obj : Cr_object.t) (plan : Dsl.Cast_plan.t) =
  let from_command_zone = Zone.equal plan.from_zone Command in
  let face = plan.face in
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
    let base = Option.value_map plan.alt_cost ~default:printed ~f:Dsl.Alt_cost.mana in
    List.fold plan.additional_costs ~init:base ~f:(fun cost -> function
      | Offspring extra -> Cr_mana_cost.add cost extra
      | Pay_life_or_discard _ | Pay_x_life | Retrace_discard_land -> cost)
  in
  let tax = ref cmd_tax_mana in
  (* Apply static cost reductions *)
  let reduction = ref 0 in
  if has_active_perm_named t ~controller:seat "Heliod, the Warped Eclipse" then
    reduction := List.sum (module Int) (opponents_in_game t seat)
      ~f:(fun s -> (player t s).cards_drawn_this_turn);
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
      List.iter (lookup_def t (Cr_object.current_face perm)).statics ~f:(function
        | Opponent_spell_tax n when not own -> tax := !tax + n
        | _ when not own -> ()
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
    match plan.alt_cost with
    | Some Bolas_citadel_life -> Cr_mana_cost.mana_value printed :: life_payments
    | _ -> life_payments
  in
  { mana = Cr_mana_cost.add_generic raw_cost !tax
  ; life_payments
  ; reduction = !reduction
  }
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
let additional_payment t seat (plan : Dsl.Cast_plan.t) =
  let discardable = List.filter (player t seat).hand ~f:(fun id ->
    not (Ids.Card_instance_id.equal id plan.obj_id)) in
  let includes cost = List.mem plan.additional_costs cost ~equal:Dsl.Additional_cost.equal in
  let retrace_lands =
    if includes Retrace_discard_land
    then Some (List.filter discardable ~f:(fun id ->
      Card.Oracle_card.is_land (obj_exn t id).oracle))
    else None
  in
  let life_or_discard = List.find_map plan.additional_costs ~f:(function
    | Pay_life_or_discard { life } -> Some life
    | Offspring _ | Pay_x_life | Retrace_discard_land -> None) in
  let required_life =
    if List.length discardable <= Bool.to_int (Option.is_some retrace_lands)
    then Option.value life_or_discard ~default:0 else 0
  in
  { retrace_lands; discardable; life_or_discard; required_life; pay_x_life = includes Pay_x_life }
;;

let spell_x_choices t seat (plan : Dsl.Cast_plan.t) ~leave_open =
  let obj = obj_exn t plan.obj_id in
  let p = player t seat in
  let face = plan.face in
  let { mana; life_payments; reduction } = effective_spell_cost t seat obj plan in
  let extra = additional_payment t seat plan in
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
    Option.map (x_choices t seat ~sources ~upper ~can_pay) ~f:(fun choices ->
      choices, maximum_mana_value mana ~reduction choices))
;;

let enumerate_targets_for_spec = Cr_engine_eval.enumerate_targets_for_spec

(* CR 601.2a–c. The card will have left its old zone by the time the
   player announces targets. This applies to every mode of a graveyard cast. *)
let legal_modes t ~caster ~is_instant ~obj_id modes =
  List.filter modes ~f:(fun (_, body) ->
    let spec = Dsl.Effect.target body in
    not (List.is_empty (enumerate_targets_for_spec t ~caster ~is_instant ~exclude_id:obj_id spec)))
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
          (lookup_def t (Option.value o.copy_of ~default:o.oracle)).statics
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
      Option.bind (counter_mana_ability (lookup_def t (Cr_object.current_face obj)))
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

let activation_x_choices t seat obj (ab : Dsl.Activated_ability_def.t) =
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
  | `Trader -> `Any_player
  | `Zedruu | `Defector | `Stiltzkin | `Yes_man -> `Opponent_player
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
  let label id = sprintf "%s (#%d)" (Cr_object.current_face (obj_exn t id)).name (Ids.Card_instance_id.to_int id) in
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
      ; Option.bind c.sacrifice_token_named ~f:(fun name ->
          (* CR 205.3m. Foundry asks for a subtype, including nontokens
             and changelings. Imported named-token costs remain literal. *)
          let foundry = String.equal (lookup_def t (Cr_object.current_face obj)).name "Retrofitter Foundry" in
          sacrifice 1 (fun id ev ->
            if foundry then Evaluated_characteristics.has_creature_type ev name
            else (obj_exn t id).is_token && String.equal ev.name name))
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
  let header = (Cr_object.current_face obj).name ^ " — " ^ ability.label in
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

let attacking t id =
  (match t.phase with Declare_attackers | Declare_blockers | Combat_damage | End_combat -> true | _ -> false)
  && List.exists t.combat.attacks ~f:(fun a -> Ids.Card_instance_id.equal id a.attacker)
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
    let legal = enumerate_targets_for_spec t ~caster:controller `Any_player in
    List.filter_map (opponents_in_game t upkeep) ~f:(fun s ->
      let target = Action.Target.Player s in
      Option.some_if
        (List.mem legal (Some target) ~equal:(Option.equal Action.Target.equal)
         && land_count t s > count)
        target))
;;

let activation_targets t ~caster ~source_id ~(eff : Dsl.Effect.t) (spec : Target_spec.t) =
  let exclude_id =
    match eff, spec with
    | Reconfigure_toggle, _ | _, `Target_other_own_permanent -> source_id
    | _ -> None
  in
  let candidates = enumerate_targets_for_spec t ~caster ?exclude_id spec in
  match eff with
  | Withdraw_attacker ->
    List.filter candidates ~f:(function Some (Permanent id) -> attacking t id | _ -> false)
  | Tap_enchanted_to_untap ->
    let eval = evaluate_battlefield t in
    List.filter candidates ~f:(function
      | Some (Permanent id) ->
        let ev = Map.find_exn eval id in
        Evaluated_characteristics.is_artifact ev || Evaluated_characteristics.is_land ev
        || Evaluated_characteristics.is_creature ev
      | _ -> false)
  | _ -> candidates
;;

let revival_target t = function
  | Some (Action.Target.Permanent id) -> Card.Oracle_card.mana_value (obj_exn t id).oracle <= 3
  | _ -> false
;;

(* The same restrictions apply when announcing a trigger, changing its
   target (CR 115.7) and resolving it (CR 608.2b). The ability's controller
   matters for hexproof even when someone else chooses the target. *)
let primary_candidates t (item : stack_item) =
  let caster = item.controller in
  let spec = item.target_rule in
  let eligible =
    match item.kind with
    | Spell { plan; _ } ->
      let is_instant = List.mem plan.face.oracle.types Instant ~equal:Card.Card_type.equal in
      let choices = enumerate_targets_for_spec t ~caster ~is_instant spec in
      (match Dsl.Spell.body plan.spell with
       | Revival -> List.filter choices ~f:(revival_target t)
       | _ -> choices)
    | Activated { source; eff; _ } ->
      let source_id = Option.some_if (same_source_object t source) source.source_id in
      activation_targets t ~caster ~source_id ~eff spec
    | Triggered { eff = Oath_land; affected_seat; _ } ->
      Option.value_map affected_seat ~default:[] ~f:(fun upkeep ->
        List.map (oath_targets t ~controller:caster ~upkeep) ~f:Option.some)
    | Triggered tr ->
      let eval = lazy (evaluate_battlefield t) in
      let exclude_id =
        Option.some_if
          (Target_spec.equal spec `Target_other_own_permanent && same_source_object t tr.source)
          tr.source.source_id
      in
      enumerate_targets_for_spec t ~caster ?exclude_id spec
      |> List.filter ~f:(function
        | Some (Permanent id) ->
          let obj = obj_exn t id in
          let ev () = Map.find_exn (Lazy.force eval) id in
          (match tr.eff, tr.label with
           | Torrential_gearhulk_etb, _ ->
             List.mem obj.oracle.types Instant ~equal:Card.Card_type.equal
           | _, ("Chandra's Incinerator burn" | "Sigil of Sleep bounce") ->
             Option.equal Seat.equal (Some (ev ()).controller) tr.affected_seat
           | _, "Heliod return enchantment" ->
             not (List.mem (lookup_def t obj.oracle).subtypes (Creature_type "God") ~equal:Subtype.equal)
           | _, "Imotekh Grand Strategist" ->
             not (Ids.Card_instance_id.equal id tr.source.source_id && same_source_object t tr.source)
             && Evaluated_characteristics.is_artifact (ev ())
           | Grasp_of_fate_etb, _ ->
             (match item.target with
              | Some (Permanent first) ->
                let version = List.Assoc.find_exn item.target_versions first ~equal:Ids.Card_instance_id.equal in
                Seat.equal (ev ()).controller version.controller_at_choice
              | _ -> true)
           | _ -> true)
        | _ -> true)
  in
  List.filter_map eligible ~f:(function
    | Some (Stack_item id) when Ids.Stack_item_id.equal item.stack_id id -> None
    | candidate -> candidate)
;;

let spell_targets t ~caster ~obj_id (face : Dsl.Face_def.selected) alt_cost =
  let spell = Dsl.Cast_plan.spell face alt_cost in
  let is_instant = List.mem face.oracle.types Instant ~equal:Card.Card_type.equal in
  let legal spec = enumerate_targets_for_spec t ~caster ~is_instant ~exclude_id:obj_id spec in
  let spec = Dsl.Spell.target spell in
  match Dsl.Spell.body spell with
  | Modal { modes; min_choices; _ } when
      List.length (legal_modes t ~caster ~is_instant ~obj_id modes) < min_choices -> []
  | Revival -> List.filter (legal spec) ~f:(revival_target t)
  | Donate_target_to_opponent when List.is_empty (legal `Opponent_player) -> []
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
          (lookup_def t (Option.value perm.copy_of ~default:perm.oracle)).statics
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
      let def = lookup_def t obj.oracle in
      if Card.Oracle_card.is_land obj.oracle
      then
        push
          (Action.Legal_choice.Play_land { card_id = id; card_name = obj.oracle.name })
          (Int_play_land { obj_id = id; from_zone; back_land = None });
      Option.iter (Dsl.Face_def.back_land def.faces) ~f:(fun mdfc ->
        push
          (Action.Legal_choice.Play_land
             { card_id = id
             ; card_name =
                 sprintf "%s // %s [Land]" (Dsl.front_face_name obj.oracle.name) mdfc.name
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
    let def = lookup_def t obj.oracle in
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
        || has_active_perm_named t ~controller:seat "Heliod, the Warped Eclipse"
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
          let targets = spell_targets t ~caster:seat ~obj_id:id face alt_cost in
          List.iter (additional_options costs) ~f:(fun (additional_costs, extra_tag) ->
            let plan target =
              Dsl.Cast_plan.create ~obj_id:id ~from_zone ~face ~alt_cost ~additional_costs ~target
            in
            (* All targets of this announcement share the same cost. *)
            match List.hd targets with
            | None -> ()
            | Some first ->
              Option.iter (spell_x_choices t seat (plan first) ~leave_open:[])
                ~f:(fun (_, effective_mana_value) ->
                  List.iter targets ~f:(fun target ->
                    push
                      (Action.Legal_choice.Cast_spell
                         { card_id = id
                         ; card_name = obj.oracle.name ^ zone_tag ^ face_tag ^ tag ^ extra_tag
                         ; from_command_zone = Zone.equal from_zone Command
                         ; effective_mana_value
                         ; target
                         })
                      (Int_cast_spell (plan target)))))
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
    List.iter (Dsl.Card_def.cast_faces def obj.oracle) ~f:consider_face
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
        if Option.equal String.equal obj.chosen_label (Some "Urza")
        then Forced Without_paying_mana_cost else Normal
      in
      consider_spell ~from_zone:Exile permission id
    | _ -> ());
  if p.great_work_access then
    List.iter (all_seats t) ~f:(fun s ->
      List.iter (player t s).graveyard ~f:(fun id ->
        let types = (obj_exn t id).oracle.types in
        if List.mem types Instant ~equal:Card.Card_type.equal || List.mem types Sorcery ~equal:Card.Card_type.equal
        then consider_spell ~from_zone:Graveyard Normal id));
  List.iter p.graveyard ~f:(fun id ->
    let def = lookup_def t (obj_exn t id).oracle in
    if List.mem def.extra_keywords Retrace ~equal:Cr_keyword.equal
    then consider_spell ~from_zone:Graveyard Retracing id;
    List.iter def.alt_costs ~f:(function
      | Flashback _ as alt -> consider_spell ~from_zone:Graveyard (Forced alt) id
      | _ -> ());
    if Set.mem p.emry_castable_artifacts id
    then consider_spell ~from_zone:Graveyard Normal id);
  let metalcraft =
    lazy (has_active_perm_named t ~controller:seat "Puresteel Paladin"
          && Map.count eval ~f:(fun ev -> Seat.equal seat ev.controller
             && Evaluated_characteristics.is_artifact ev) >= 3)
  in
  let offer (obj : Cr_object.t) (ev : Evaluated_characteristics.t option)
      (ab : Dsl.Activated_ability_def.t) =
    let id = obj.id in
    let sick = Option.exists ev ~f:(summoning_sick obj) in
    let used =
      if (lookup_def t (Cr_object.current_face obj)).is_planeswalker || Dsl.Effect.equal ab.body Vivi_add_mana
      then obj.activated_this_turn > 0
      else List.mem obj.used_abilities ab.label ~equal:String.equal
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
          List.mem obj.used_abilities "Attacked" ~equal:String.equal
          && List.count obj.used_abilities ~f:(String.equal ab.label) < limit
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
        Option.iter (activation_x_choices t seat obj ab) ~f:(fun choices ->
          let targets =
            let targets = activation_targets t ~caster:seat ~source_id:(Some id) ~eff:ab.body (Dsl.Effect.target ab.body) in
            match ab.body with
            | Up_to_one_target _ -> None :: targets
            | Reconfigure_toggle when Option.is_some obj.attached_to -> None :: targets
            | _ -> targets
          in
          let display_label =
            match ab.body with
            | Dsl.Effect.Vivi_add_mana ->
              let pow = power in
              sprintf "Add %d mana ({U}/{R})" pow
            | _ -> ab.label
          in
          List.iter targets ~f:(fun target ->
            let display_label =
              match target with
              | Some (Permanent gid) when Zone.equal (obj_exn t gid).zone Graveyard ->
                display_label ^ " — " ^ (obj_exn t gid).oracle.name
              | None when Dsl.Effect.equal ab.body Reconfigure_toggle -> "Unattach {2}{U}"
              | _ -> display_label
            in
            push
              (Cast_spell
                 { card_id = id
                 ; card_name = sprintf "Activate: %s — %s" (Cr_object.current_face obj).name display_label
                 ; from_command_zone = false
                 ; effective_mana_value =
                     maximum_mana_value ab.cost.mana ~reduction:0 choices
                 ; target
                 })
              (Int_activate_ability
                 { obj_id = id; kind = Printed; ability = ab
                 ; targets = Dsl.Bound_targets.for_ability ab.body target; chosen_x = None })))))
  in
  List.iter p.graveyard ~f:(fun id ->
    let obj = obj_exn t id in
    List.iter (lookup_def t obj.oracle).activated ~f:(offer obj None));
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when not obj.phased_out && Seat.equal ev.controller seat ->
      let abilities =
        if obj.face_down then (
          match (lookup_def t obj.oracle).faces with
          | Disguisable { turn_up_cost; _ } -> [ Dsl.turn_face_up turn_up_cost ]
          | Single | Split _ | Modal_spell _ | Modal_land _ -> [])
        else (lookup_def t (Cr_object.current_face obj)).activated
      in
      if not ev.abilities_removed then List.iter abilities ~f:(offer obj (Some ev));
      if ev.can_switch_pt then offer obj (Some ev) Dsl.fumarole_switch;
      if List.mem ev.subtypes Equipment ~equal:Subtype.equal && Lazy.force metalcraft
         && (ev.abilities_removed || not (List.mem abilities Dsl.free_equip ~equal:Dsl.Activated_ability_def.equal))
      then offer obj (Some ev) Dsl.free_equip;
      if obj.tapped && Evaluated_characteristics.is_creature ev &&
         List.exists t.battlefield ~f:(fun aid ->
           let a = obj_exn t aid in
           String.equal a.oracle.name "Umbral Mantle" && not a.phased_out
           && Option.equal Ids.Card_instance_id.equal a.attached_to (Some id)
           && Option.exists (Map.find eval aid) ~f:(fun e -> not e.abilities_removed))
      then offer obj (Some ev) Dsl.mantle_pump
    | _ -> ());
  List.iter p.hand ~f:(fun id ->
    let obj = obj_exn t id in
    let def = lookup_def t obj.oracle in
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
      Option.iter (activation_x_choices t seat obj ability) ~f:(fun choices ->
        let targets = enumerate_targets_for_spec t ~caster:seat (Dsl.Effect.target body) in
        let targets = match body with Up_to_one_target _ -> None :: targets | _ -> targets in
        List.iter targets ~f:(fun target ->
          push
            (Cast_spell
               { card_id = id
               ; card_name = obj.oracle.name ^ " [" ^ label ^ "]"
               ; from_command_zone = false
               ; effective_mana_value = maximum_mana_value mana ~reduction:0 choices
               ; target
               })
            (Int_activate_ability
               { obj_id = id; kind; ability
               ; targets = Dsl.Bound_targets.for_ability body target; chosen_x = None })))
    in
    Option.iter def.cycling ~f:(fun mana -> offer_hand_ability Cycling "Cycling" mana (Draw 1));
    Option.iter def.channel ~f:(fun (cost, body) ->
      let mana =
        if String.equal obj.oracle.name "Otawara, Soaring City"
        then (
          let legends = Map.count eval ~f:(fun ev ->
            Seat.equal ev.controller seat && ev.is_legendary
            && Evaluated_characteristics.is_creature ev) in
          Cr_mana_cost.reduce_generic cost legends)
        else cost
      in
      offer_hand_ability Channel "Channel" mana body));
  (Action.Legal_choice.Pass, Int_pass) :: List.rev !out
;;

open! Core
open Quadrille_protocol
open Cr_types

module Layer = struct
  type t =
    | L1_copy
    | L2_control
    | L3_text
    | L4_type
    | L5_color
    | L6_ability
    | L7a_cda
    | L7b_set_pt
    | L7c_modify_pt
    | L7d_switch_pt
  [@@deriving sexp, compare, equal, enumerate]
end

module Filter = struct
  type t =
    | Specific of Ids.Card_instance_id.t
    | Attached_to_source
    | All_creatures
    | Own_creatures of Seat.t
    | Opponent_creatures of Seat.t
    | Other_own_artifact_creatures of Seat.t
    | Creatures_matching of
        { controller : Seat.t
        ; other_only : bool
        ; subtype : Subtype.t option
        ; opp_only : bool
        }
    | All_nonbasic_lands
    | All_lands
    | All_permanents_controlled_by of Seat.t
    | Resolved_group of Timestamp.t Ids.Card_instance_id.Map.t
        (** CR 611.2c. Fixed at resolution. Timestamps distinguish a
            returning card from the object that left (CR 400.7). *)
  [@@deriving sexp, compare, equal]
end

module Modification = struct
  type t =
    | Copy_oracle of Card.Oracle_card.t
    | Set_controller of Seat.t
    | Override_name of string
    | Add_type of Card.Card_type.t
    | Set_types_and_subtypes of
        { types : Card.Card_type.t list
        ; subtypes : Subtype.t list
        }
    | Become_basic_land of Basic_land_type.t
    | Add_basic_land_type of Basic_land_type.t
    | Set_colors of Card.Color.t list
    | Add_color of Card.Color.t
    | Remove_all_abilities
    | Add_keyword of Cr_keyword.t
    | Grant_tap_colorless
    | Grant_sokratic_dialogue
    | Grant_switch_pt
    | Cant_attack_seat of Seat.t
    | Cant_block
    | Set_cda_pt of int * int
    | Set_base_pt of int * int
    | Modify_pt of int * int
    | Switch_pt
  [@@deriving sexp, compare, equal]

  let layer : t -> Layer.t = function
    | Copy_oracle _ -> L1_copy
    | Set_controller _ -> L2_control
    | Override_name _ -> L3_text
    | Add_type _
    | Set_types_and_subtypes _
    | Become_basic_land _
    | Add_basic_land_type _ -> L4_type
    | Set_colors _ | Add_color _ -> L5_color
    | Remove_all_abilities
    | Add_keyword _
    | Grant_tap_colorless
    | Grant_sokratic_dialogue
    | Grant_switch_pt
    | Cant_attack_seat _
    | Cant_block -> L6_ability
    | Set_cda_pt _ -> L7a_cda
    | Set_base_pt _ -> L7b_set_pt
    | Modify_pt _ -> L7c_modify_pt
    | Switch_pt -> L7d_switch_pt
  ;;
end

module Continuous_effect = struct
  type t =
    { id : Effect_id.t
    ; source_id : Ids.Card_instance_id.t option
    ; source_controller : Seat.t
    ; timestamp : Timestamp.t
    ; duration : Duration.t
    ; filter : Filter.t
    ; modification : Modification.t
    ; from_static_ability : bool
    }
  [@@deriving sexp, compare, equal]
end

module Eval_context = struct
  type t =
    { active_seat : Seat.t
    ; life_of : Seat.t -> int
    ; hand_size_of : Seat.t -> int
    ; extra_defs : Cr_card_dsl.Card_def.t String.Map.t
    }
end

(* CR 205.4b–c, 707.2. The protocol has no Basic field. Recognize the
   printed basics before any name or type changes, including on a copy. *)
let has_basic_supertype oracle =
  Card.Oracle_card.is_land oracle
  && Quadrille_core.Card_metadata.is_basic_land_name oracle.name
;;

let subtype_matches (a : Subtype.t) (b : Subtype.t) =
  match a, b with
  | ( (Creature_type s1 | Artifact_creature_type s1)
    , (Creature_type s2 | Artifact_creature_type s2) ) -> String.Caseless.equal s1 s2
  | _ -> Subtype.equal a b
;;

let base_characteristics ?extra_defs (obj : Cr_object.t) : Evaluated_characteristics.t =
  let oracle = Option.value obj.copy_of ~default:obj.oracle in
  let is_planeswalker = (Cr_card_dsl.lookup ?extra_defs oracle).is_planeswalker in
  let colors =
    if obj.is_token && Option.is_none obj.copy_of
    then List.dedup_and_sort oracle.color_identity ~compare:Card.Color.compare
    else List.dedup_and_sort oracle.mana_cost.colored ~compare:Card.Color.compare
  in
  let keywords = List.map oracle.keywords ~f:Cr_keyword.of_protocol_keyword in
  let keywords =
    if Option.is_none obj.copy_of then obj.intrinsic_keywords @ keywords else keywords
  in
  let keywords =
    if obj.cant_be_blocked_this_turn
    then Cr_keyword.Cant_be_blocked :: keywords
    else keywords
  in
  { name = oracle.name
  ; controller = Cr_object.base_controller obj
  ; owner = obj.owner
  ; is_planeswalker
  ; types = (if is_planeswalker then [] else oracle.types)
  ; subtypes = obj.subtypes
  (* CR 702.73a, 613.3: changeling applies before other layer-4 effects.
     A later type-setting effect can supersede it, but layer 6 cannot undo it. *)
  ; all_creature_types = List.mem keywords Changeling ~equal:Cr_keyword.equal
  ; colors
  ; keywords = List.dedup_and_sort keywords ~compare:Cr_keyword.compare
  ; base_power = oracle.power
  ; base_toughness = oracle.toughness
  ; power = oracle.power
  ; toughness = oracle.toughness
  ; abilities_removed = false
  ; basic_land_mana_removed = false
  ; is_basic = has_basic_supertype oracle
  ; is_legendary = oracle.is_legendary
  ; mana_value = Card.Oracle_card.mana_value oracle
  ; cant_attack_seats = []
  ; cant_block = obj.cant_block_this_turn
  ; extra_mana_ability_colorless = false
  ; sokratic_dialogue = false
  ; can_switch_pt = false
  }
;;

let in_group members (obj : Cr_object.t) =
  Option.exists (Map.find members obj.id) ~f:(Timestamp.equal obj.timestamp)
;;

let matches_filter
  ~(eff : Continuous_effect.t)
  ~(find_source : Ids.Card_instance_id.t -> Cr_object.t option)
  ~(target_obj : Cr_object.t)
  ~(target_eval : Evaluated_characteristics.t)
  =
  match eff.filter with
  | Specific id -> Ids.Card_instance_id.equal target_obj.id id
  | Resolved_group members -> in_group members target_obj
  | Attached_to_source ->
    (match eff.source_id with
     | None -> false
     | Some src_id ->
       (match find_source src_id with
        | None -> false
        | Some src_obj ->
          Option.equal Ids.Card_instance_id.equal src_obj.attached_to (Some target_obj.id)))
  | All_creatures -> Evaluated_characteristics.is_creature target_eval
  | Own_creatures seat ->
    Evaluated_characteristics.is_creature target_eval
    && Seat.equal target_eval.controller seat
  | Opponent_creatures seat ->
    Evaluated_characteristics.is_creature target_eval
    && not (Seat.equal target_eval.controller seat)
  | Other_own_artifact_creatures seat ->
    let is_self =
      Option.equal Ids.Card_instance_id.equal eff.source_id (Some target_obj.id)
    in
    (not is_self)
    && Seat.equal target_eval.controller seat
    && Evaluated_characteristics.is_creature target_eval
    && Evaluated_characteristics.is_artifact target_eval
  | Creatures_matching { controller; other_only; subtype; opp_only } ->
    let is_self =
      Option.equal Ids.Card_instance_id.equal eff.source_id (Some target_obj.id)
    in
    let ctrl_ok =
      if opp_only
      then not (Seat.equal target_eval.controller controller)
      else Seat.equal target_eval.controller controller
    in
    let subtype_ok =
      match subtype with
      | None -> true
      | Some (Creature_type _ | Artifact_creature_type _)
        when target_eval.all_creature_types -> true
      | Some sub -> List.exists target_eval.subtypes ~f:(subtype_matches sub)
    in
    Evaluated_characteristics.is_creature target_eval
    && ctrl_ok
    && ((not other_only) || not is_self)
    && subtype_ok
  | All_nonbasic_lands ->
    Evaluated_characteristics.is_land target_eval
    && not target_eval.is_basic
  | All_lands -> Evaluated_characteristics.is_land target_eval
  | All_permanents_controlled_by seat -> Seat.equal target_eval.controller seat
;;

let apply_modification ~extra_defs (c : Evaluated_characteristics.t) (m : Modification.t)
  : Evaluated_characteristics.t
  =
  match m with
  | Copy_oracle oracle ->
    let is_planeswalker = (Cr_card_dsl.lookup ~extra_defs oracle).is_planeswalker in
    let colors =
      List.dedup_and_sort oracle.mana_cost.colored ~compare:Card.Color.compare
    in
    let keywords =
      List.map oracle.keywords ~f:Cr_keyword.of_protocol_keyword
      |> List.dedup_and_sort ~compare:Cr_keyword.compare
    in
    { c with
      name = oracle.name
    ; all_creature_types = false
    ; is_planeswalker
    ; types = (if is_planeswalker then [] else oracle.types)
    ; colors
    ; keywords
    ; base_power = oracle.power
    ; base_toughness = oracle.toughness
    ; power = oracle.power
    ; toughness = oracle.toughness
    ; is_basic = has_basic_supertype oracle
    ; is_legendary = oracle.is_legendary
    ; mana_value = Card.Oracle_card.mana_value oracle
    }
  | Set_controller seat -> { c with controller = seat }
  | Override_name name -> { c with name }
  | Add_type ct ->
    if List.mem c.types ct ~equal:Card.Card_type.equal
    then c
    else { c with types = ct :: c.types }
  | Set_types_and_subtypes { types; subtypes } ->
    (* CR 205.1a–b. Setting types replaces the whole type line. Add_type retains it. *)
    { c with types; subtypes; is_planeswalker = false; all_creature_types = false }
  | Become_basic_land blt ->
    (* CR 305.7: Setting a land's subtype to a basic land type replaces its land
       subtypes and removes abilities generated from its rules text! *)
    let non_basic_subtypes =
      List.filter c.subtypes ~f:(function
        | Subtype.Basic _ -> false
        | _ -> true)
    in
    { c with
      subtypes = Subtype.Basic blt :: non_basic_subtypes
    ; abilities_removed = true
    ; keywords = []
    }
  | Add_basic_land_type blt ->
    let sub = Subtype.Basic blt in
    if List.mem c.subtypes sub ~equal:Subtype.equal
    then c
    else { c with subtypes = sub :: c.subtypes }
  | Set_colors colors -> { c with colors }
  | Add_color col ->
    if List.mem c.colors col ~equal:Card.Color.equal
    then c
    else { c with colors = col :: c.colors }
  | Remove_all_abilities ->
    (* Unlike setting a basic land type in layer 4 (CR 305.7), layer 6
       also removes the intrinsic mana abilities of the resulting types. *)
    { c with
      abilities_removed = true
    ; basic_land_mana_removed = true
    (* CR 609.4, 613.11. Attack_haste represents the Aura's permission
       to attack as though the creature had haste. It is not an ability
       of the enchanted creature. *)
    ; keywords = List.filter c.keywords ~f:(Cr_keyword.equal Attack_haste)
    ; extra_mana_ability_colorless = false
    ; sokratic_dialogue = false
    ; can_switch_pt = false
    }
  | Add_keyword kw ->
    if List.mem c.keywords kw ~equal:Cr_keyword.equal
    then c
    else { c with keywords = kw :: c.keywords }
  | Grant_tap_colorless -> { c with extra_mana_ability_colorless = true }
  | Grant_sokratic_dialogue -> { c with sokratic_dialogue = true }
  | Grant_switch_pt -> { c with can_switch_pt = true }
  | Cant_attack_seat seat ->
    if List.mem c.cant_attack_seats seat ~equal:Seat.equal
    then c
    else { c with cant_attack_seats = seat :: c.cant_attack_seats }
  | Cant_block -> { c with cant_block = true }
  | Set_cda_pt (p, t) ->
    { c with base_power = Some p; base_toughness = Some t; power = Some p; toughness = Some t }
  | Set_base_pt (p, t) ->
    { c with base_power = Some p; base_toughness = Some t; power = Some p; toughness = Some t }
  | Modify_pt (dp, dt) ->
    (match c.power, c.toughness with
     | Some p, Some t -> { c with power = Some (p + dp); toughness = Some (t + dt) }
     | _ -> c)
  | Switch_pt ->
    (match c.power, c.toughness with
     | Some p, Some t -> { c with power = Some t; toughness = Some p }
     | _ -> c)
;;

(** CR 613.8 Dependency check within a single layer:
    Effect [a] depends on effect [b] if both are in the same layer and applying [b]
    would remove [a]'s source ability (e.g., Blood Moon turning Urborg into a Mountain)
    or change whether [a]'s filter matches an object. *)
let depends_on
  ~(obj_map : Cr_object.t Ids.Card_instance_id.Map.t)
  ~(eval_map : Evaluated_characteristics.t Ids.Card_instance_id.Map.t)
  (a : Continuous_effect.t)
  (b : Continuous_effect.t)
  =
  if Effect_id.equal a.id b.id
  then false
  else (
    match b.modification with
    | Become_basic_land _ | Remove_all_abilities ->
      (* CR 613.8a. Removing the static ability that generates [a] takes
         precedence over [a]. Removing abilities from its recipient alone
         does not, so two effects on that recipient still use timestamps. *)
      (match a.source_id with
       | Some src_id when a.from_static_ability ->
         (match Map.find obj_map src_id, Map.find eval_map src_id with
          | Some src_obj, Some src_eval ->
            matches_filter ~eff:b ~find_source:(Map.find obj_map) ~target_obj:src_obj ~target_eval:src_eval
          | _ -> false)
       | _ -> false)
    | Set_types_and_subtypes _ | Add_type _ ->
      (* Type-changing effect may change whether another type-filtered effect applies *)
      (match a.filter with
       | All_creatures
       | Own_creatures _
       | Opponent_creatures _
       | Other_own_artifact_creatures _
       | Creatures_matching _
       | All_nonbasic_lands
       | All_lands ->
         (match b.filter with
          | Specific _ | Attached_to_source -> true
          | _ -> false)
       | _ -> false)
    | _ -> false)
;;

let compare_by_timestamp (a : Continuous_effect.t) (b : Continuous_effect.t) =
  match Timestamp.compare a.timestamp b.timestamp with
  | 0 -> Effect_id.compare a.id b.id
  | c -> c
;;

(* Capture static membership while the object still exists. A later
   grant may mask an earlier one, so keep the entire layer-2 history. *)
let static_control_grants ?extra_defs obj ~(active_effects : Continuous_effect.t list) ~find_source =
  List.sort active_effects ~compare:compare_by_timestamp
  |> List.fold ~init:(base_characteristics ?extra_defs obj, Int.Set.empty)
       ~f:(fun (target_eval, grants) eff ->
         match eff.modification with
         | Set_controller controller
           when matches_filter ~eff ~find_source ~target_obj:obj ~target_eval ->
           let grants = if eff.from_static_ability then Set.add grants eff.id else grants in
           { target_eval with controller }, grants
         | _ -> target_eval, grants)
  |> snd
;;

(* CR 702.26f, 800.4a. Only an existing grant can survive phasing.
   Once membership is fixed the last surviving layer-2 effect wins. *)
let phased_controller
  ?(static_grants = Int.Set.empty)
  (obj : Cr_object.t)
  ~(active_effects : Continuous_effect.t list)
  =
  List.filter_map active_effects ~f:(fun eff ->
    match eff.modification, eff.filter with
    | Set_controller seat, _ when eff.from_static_ability ->
      Option.some_if (Set.mem static_grants eff.id) (eff, seat)
    | Set_controller seat, Specific id when Ids.Card_instance_id.equal obj.id id ->
      Some (eff, seat)
    | Set_controller seat, Resolved_group members when in_group members obj ->
      Some (eff, seat)
    | _ -> None)
  |> List.max_elt ~compare:(fun (a, _) (b, _) -> compare_by_timestamp a b)
  |> Option.value_map ~default:(Cr_object.base_controller obj) ~f:snd
;;

(** Sort effects in a single layer by CR 613.8 dependency, breaking ties by timestamp. *)
let order_effects_in_layer ~obj_map ~eval_map (effects : Continuous_effect.t list) =
  let sorted_by_ts = List.sort effects ~compare:compare_by_timestamp in
  let rec pick_order remaining acc =
    match remaining with
    | [] -> List.rev acc
    | _ ->
      let independent =
        List.find remaining ~f:(fun eff ->
          not
            (List.exists remaining ~f:(fun other ->
               depends_on ~obj_map ~eval_map eff other)))
      in
      let chosen =
        match independent with
        | Some e -> e
        | None ->
          (* Dependency loop (CR 613.8b): fall back to earliest timestamp *)
          List.hd_exn remaining
      in
      let next_rem =
        List.filter remaining ~f:(fun e -> not (Effect_id.equal e.id chosen.id))
      in
      pick_order next_rem (chosen :: acc)
  in
  pick_order sorted_by_ts []
;;

let evaluate_battlefield
  ~(ctx : Eval_context.t)
  ~(objects : Cr_object.t list)
  ~(active_effects : Continuous_effect.t list)
  ~static_effects_for
  =
  let apply_modification = apply_modification ~extra_defs:ctx.extra_defs in
  let bf_objects =
    List.filter objects ~f:(fun o ->
      Zone.equal o.zone Battlefield && not o.phased_out)
  in
  let obj_map =
    List.map bf_objects ~f:(fun o -> o.id, o) |> Ids.Card_instance_id.Map.of_alist_exn
  in
  let init_eval =
    List.map bf_objects ~f:(fun o -> o.id, base_characteristics ~extra_defs:ctx.extra_defs o)
    |> Ids.Card_instance_id.Map.of_alist_exn
  in
  let apply_layer (eval_map : Evaluated_characteristics.t Ids.Card_instance_id.Map.t) (layer : Layer.t) =
    (* Gather static effects from battlefield objects whose abilities haven't been removed yet *)
    let static_effs =
      List.concat_map bf_objects ~f:(fun obj ->
        let source_eval = Map.find_exn eval_map obj.id in
        if source_eval.abilities_removed
        then []
        else
          static_effects_for ~ctx ~obj ~eval_so_far:eval_map
          |> List.filter ~f:(fun (e : Continuous_effect.t) ->
            Layer.equal (Modification.layer e.modification) layer))
    in
    let floating_effs =
      List.filter active_effects ~f:(fun e ->
        Layer.equal (Modification.layer e.modification) layer
        &&
        if e.from_static_ability
        then (
          match e.source_id with
          | None -> true
          | Some sid ->
            (match Map.find eval_map sid with
             | Some se -> not se.abilities_removed
             | None -> false))
        else true)
    in
    let layer_effs =
      order_effects_in_layer ~obj_map ~eval_map (static_effs @ floating_effs)
    in
    (* Apply each effect in dependency/timestamp order, re-checking source ability status
       for static abilities in case an earlier effect in this layer removed them! *)
    let after_effs =
      List.fold layer_effs ~init:eval_map ~f:(fun acc eff ->
        let source_suppressed =
          eff.from_static_ability
          &&
          match eff.source_id with
          | None -> false
          | Some sid ->
            (match Map.find acc sid with
             | Some se -> se.abilities_removed
             | None -> true)
        in
        if source_suppressed
        then acc
        else
          Map.mapi acc ~f:(fun ~key:id ~data:cur_eval ->
            let target_obj = Map.find_exn obj_map id in
            if matches_filter ~eff ~find_source:(Map.find obj_map) ~target_obj ~target_eval:cur_eval
            then apply_modification cur_eval eff.modification
            else cur_eval))
    in
    (* In Layer 7c, also apply +1/+1 and -1/-1 counters on each creature! *)
    if Layer.equal layer L7c_modify_pt
    then
      Map.mapi after_effs ~f:(fun ~key:id ~data:cur_eval ->
        let obj = Map.find_exn obj_map id in
        let plus = Cr_object.counter_count obj Plus_one in
        let minus = Cr_object.counter_count obj Minus_one in
        let net = plus - minus in
        if net = 0
        then cur_eval
        else apply_modification cur_eval (Modify_pt (net, net)))
    else after_effs
  in
  List.fold Layer.all ~init:init_eval ~f:apply_layer
;;

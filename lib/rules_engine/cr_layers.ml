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

  let to_int = function
    | L1_copy -> 0
    | L2_control -> 1
    | L3_text -> 2
    | L4_type -> 3
    | L5_color -> 4
    | L6_ability -> 5
    | L7a_cda -> 6
    | L7b_set_pt -> 7
    | L7c_modify_pt -> 8
    | L7d_switch_pt -> 9
  ;;

  let bit l = 1 lsl to_int l
end

module Modification = struct
  type t =
    | Copy_oracle of Card.Oracle_card.t
    | Copy_face of Printed_characteristics.t
    | Set_controller of Seat.t
    | Override_name of string
    | Add_legendary
    | Remove_legendary
    | Add_type of Card.Card_type.t
    | Add_subtype of Subtype.t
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
    | Grant_ability of Granted_ability.t
    | Cant_attack_seat of Seat.t
    | Restrict of Restriction.t
    | Cant_block
    | Set_cda_pt of int * int
    | Set_base_pt of int * int
    | Set_base_stat of [ `Power | `Toughness ] * int
    | Modify_pt of int * int
    | Switch_pt
  [@@deriving sexp, compare, equal]

  let layer : t -> Layer.t = function
    | Copy_oracle _ | Copy_face _ -> L1_copy
    | Set_controller _ -> L2_control
    | Override_name _ -> L3_text
    | Add_legendary
    | Remove_legendary
    | Add_type _
    | Add_subtype _
    | Set_types_and_subtypes _
    | Become_basic_land _
    | Add_basic_land_type _ -> L4_type
    | Set_colors _ | Add_color _ -> L5_color
    | Remove_all_abilities
    | Add_keyword _
    | Grant_ability _
    | Cant_attack_seat _
    | Restrict _
    | Cant_block -> L6_ability
    | Set_cda_pt _ -> L7a_cda
    | Set_base_pt _ | Set_base_stat _ -> L7b_set_pt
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
    ; filter : Object_filter.t
    ; modification : Modification.t
    ; from_static_ability : bool
    }
  [@@deriving sexp, compare, equal]
end

module Eval_context = struct
  type t =
    { active_seat : Seat.t
    ; world : Eval_filter.world
    ; extra_defs : Cr_card_dsl.Card_def.t String.Map.t
    }
end

let base_characteristics_with_def
  ~(def : Cr_card_dsl.Card_def.t)
  ~face
  (obj : Cr_object.t)
  : Evaluated_characteristics.t
  =
  let module Printed = Printed_characteristics.For_layers_and_view in
  let oracle = Printed.to_oracle face in
  let is_planeswalker = def.is_planeswalker in
  let mana_cost =
    Option.value_or_thunk def.mana_cost_override
      ~default:(fun () -> Cr_mana_cost.of_protocol oracle.mana_cost)
  in
  let colors =
    (* CR 702.114. Devoid defines color in every zone. Its mana symbols
       still count towards devotion and Commander color identity. *)
    if List.mem def.extra_keywords Devoid ~equal:Cr_keyword.equal then []
    else if Option.is_some (Printed.token_text face)
    then List.dedup_and_sort oracle.color_identity ~compare:Card.Color.compare
    else List.filter Card.Color.all ~f:(Cr_mana_cost.has_color mana_cost)
  in
  let keywords =
    match def.extra_keywords, oracle.keywords with
    | [], [] -> []
    | extra, [] -> List.dedup_and_sort extra ~compare:Cr_keyword.compare
    | [], proto ->
      List.map proto ~f:Cr_keyword.of_protocol_keyword
      |> List.dedup_and_sort ~compare:Cr_keyword.compare
    | extra, proto ->
      extra @ List.map proto ~f:Cr_keyword.of_protocol_keyword
      |> List.dedup_and_sort ~compare:Cr_keyword.compare
  in
  (* CR 208.2a: If a creature's printed P/T is defined by a [*/*] characteristic-defining
     ability (Layer 7a), an undefined [*] evaluates to 0 when the CDA is suppressed in
     Layer 6 — never to a placeholder estimate from a deck export. *)
  let has_self_cda_pt =
    Option.is_some (Cr_card_dsl.Static_def.self_cda_pt def.statics)
  in
  let base_power = if has_self_cda_pt then Some 0 else oracle.power in
  let base_toughness = if has_self_cda_pt then Some 0 else oracle.toughness in
  { name = oracle.name
  ; face
  ; controller = Cr_object.base_controller obj
  ; owner = obj.owner
  ; is_planeswalker
  ; types = (if is_planeswalker then [] else oracle.types)
  ; subtypes = Option.value (Printed.subtypes face) ~default:def.subtypes
  (* CR 702.73a, 613.3: changeling applies before other layer-4 effects.
     A later type-setting effect can supersede it, but layer 6 cannot undo it. *)
  ; all_creature_types =
      (not (List.is_empty keywords))
      && List.mem keywords Changeling ~equal:Cr_keyword.equal
  ; colors
  ; keywords
  ; base_power
  ; base_toughness
  ; power = base_power
  ; toughness = base_toughness
  ; abilities_removed = false
  ; basic_land_mana_removed = false
  ; is_basic = Printed.is_basic face
  ; is_legendary = oracle.is_legendary
  ; mana_cost
  ; mana_value = Cr_mana_cost.mana_value mana_cost
  ; granted_abilities = []
  ; cant_attack_seats = []
  ; restrictions = []
  ; cant_block = false
  }
;;

let base_characteristics ~extra_defs (obj : Cr_object.t) : Evaluated_characteristics.t =
  let face = Cr_object.current_face obj in
  let def = Cr_card_dsl.rules_for_face ~extra_defs face in
  base_characteristics_with_def ~def ~face obj
;;

let outside_battlefield ~extra_defs (obj : Cr_object.t) =
  if Zone.equal obj.zone Battlefield then invalid_arg "Use the layer snapshot on the battlefield";
  base_characteristics ~extra_defs obj
;;

let matches_filter
  ~world
  ~(eff : Continuous_effect.t)
  ~find_source
  ~target_obj
  ~target_eval
  =
  let ctx : Eval_filter.context =
    { world
    ; controller = eff.source_controller
    ; source = Option.bind eff.source_id ~f:find_source
    ; affected = None
    ; x = 0
    ; trigger_amount = 0
    }
  in
  Eval_filter.matches ctx eff.filter target_obj target_eval
;;

let apply_modification ~extra_defs ~obj (c : Evaluated_characteristics.t) (m : Modification.t)
  : Evaluated_characteristics.t
  =
  match m with
  | Copy_face face -> base_characteristics ~extra_defs { obj with copy_of = Some face }
  | Copy_oracle oracle ->
    base_characteristics ~extra_defs
      { obj with copy_of = Some (Printed_characteristics.of_oracle oracle) }
  | Set_controller seat -> { c with controller = seat }
  | Override_name name -> { c with name }
  | Add_legendary -> { c with is_legendary = true }
  | Remove_legendary -> { c with is_legendary = false }
  | Add_type ct ->
    if List.mem c.types ct ~equal:Card.Card_type.equal
    then c
    else { c with types = ct :: c.types }
  | Add_subtype sub ->
    if List.mem c.subtypes sub ~equal:Subtype.equal then c
    else { c with subtypes = sub :: c.subtypes }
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
    ; granted_abilities = []
    (* CR 609.4, 613.11. Attack_haste represents the Aura's permission
       to attack as though the creature had haste. It is not an ability
       of the enchanted creature. *)
    ; keywords = List.filter c.keywords ~f:(Cr_keyword.equal Attack_haste)
    }
  | Add_keyword kw ->
    if List.mem c.keywords kw ~equal:Cr_keyword.equal
    then c
    else { c with keywords = kw :: c.keywords }
  | Grant_ability ability -> { c with granted_abilities = ability :: c.granted_abilities }
  | Cant_attack_seat seat ->
    if List.mem c.cant_attack_seats seat ~equal:Seat.equal
    then c
    else { c with cant_attack_seats = seat :: c.cant_attack_seats }
  (* CR 611.1, 613.11. An external restriction changes the rules, not
     the object's abilities. Removing abilities cannot remove it. *)
  | Restrict action -> { c with restrictions = action :: c.restrictions }
  | Cant_block -> { c with cant_block = true }
  | Set_cda_pt (p, t) ->
    { c with base_power = Some p; base_toughness = Some t; power = Some p; toughness = Some t }
  | Set_base_stat (`Power, p) -> { c with base_power = Some p; power = Some p }
  | Set_base_stat (`Toughness, t) ->
    { c with base_toughness = Some t; toughness = Some t }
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

let compare_by_timestamp (a : Continuous_effect.t) (b : Continuous_effect.t) =
  match Timestamp.compare a.timestamp b.timestamp with
  | 0 -> Effect_id.compare a.id b.id
  | c -> c
;;

(* Capture static membership while the object still exists. A later
   grant may mask an earlier one, so keep the entire layer-2 history. *)
let static_control_grants ~(ctx : Eval_context.t) obj ~(active_effects : Continuous_effect.t list) ~find_source =
  List.sort active_effects ~compare:compare_by_timestamp
  |> List.fold ~init:(base_characteristics ~extra_defs:ctx.extra_defs obj, Int.Set.empty)
       ~f:(fun (target_eval, grants) eff ->
         match eff.modification with
         | Set_controller controller
           when matches_filter ~world:ctx.world ~eff ~find_source ~target_obj:obj ~target_eval ->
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
    | Set_controller seat, Resolved_group members when Option.exists (Map.find members obj.id) ~f:(Timestamp.equal obj.timestamp) ->
      Some (eff, seat)
    | _ -> None)
  |> List.max_elt ~compare:(fun (a, _) (b, _) -> compare_by_timestamp a b)
  |> Option.value_map ~default:(Cr_object.base_controller obj) ~f:snd
;;

(* A mana-value comparison can also read P/T, e.g. through Count_objects
   or Sum_power on a different permanent. Keep all quantities on the probe path. *)
let rec filter_ignores_pt (filter : Object_filter.t) =
  match filter with
  | Power _ | Toughness _ | Mana_value _ -> false
  | And fs | Or fs -> List.for_all fs ~f:filter_ignores_pt
  | Not f -> filter_ignores_pt f
  | Any | Self | Attached_to_source | Paired_with_source | Specific _ | Resolved_group _
  | Named _ | In_zone _ | Has_type _ | Has_subtype _ | Has_basic_land_type _
  | Has_color _ | Colorless | Monocolored | Legendary | Basic | Token | Historic
  | Planeswalker | Permanent | Controlled_by _ | Owned_by _ | Tapped | Attacking
  | Attacked_this_turn | Prepared | Damaged_by_source_this_turn | Phased_by_source
  | Dealt_damage_this_turn | Suspected | Has_counter _ | Has_keyword _ -> true
;;

let changes_only_pt modification =
  match Modification.layer modification with
  | L7a_cda | L7b_set_pt | L7c_modify_pt | L7d_switch_pt -> true
  | L1_copy | L2_control | L3_text | L4_type | L5_color | L6_ability -> false
;;

(* CR 613.8. Test each dependency against the complete hypothetical snapshot.
   A count in the predicate on one object may change because a different object
   gained a type. Reconsider dependencies after each effect, sharing each probe
   between candidates and the eventual application. *)
let apply_in_dependency_order ~obj_map ~world ~apply_modification eval_map effects =
  let enabled eval (eff : Continuous_effect.t) =
    not eff.from_static_ability
    || match eff.source_id with
       | None -> true
       | Some id ->
         Option.exists (Map.find eval id) ~f:(fun (ev : Evaluated_characteristics.t) ->
           not ev.abilities_removed)
  in
  let matches world eff id target_eval =
    matches_filter ~world ~eff ~find_source:(Map.find obj_map)
      ~target_obj:(Map.find_exn obj_map id) ~target_eval
  in
  let rec loop eval remaining =
    let before = world eval in
    let probe (eff : Continuous_effect.t) =
      let apply ~key:id ~data:ev =
        if matches before eff id ev
        then apply_modification ~obj:(Map.find_exn obj_map id) ev eff.modification
        else ev
      in
      (* Resolved grants often refer to one of many tokens. Share the rest
         of the snapshot, still checking the visit timestamp on each id. *)
      let update map id =
        Map.change map id ~f:(Option.map ~f:(fun ev -> apply ~key:id ~data:ev))
      in
      match eff.filter with
      | Specific id -> update eval id
      | Self -> Option.value_map eff.source_id ~default:eval ~f:(update eval)
      | Resolved_group members when Map.length members < Map.length eval / 2 ->
        Map.fold members ~init:eval ~f:(fun ~key ~data:_ acc -> update acc key)
      | _ -> Map.mapi eval ~f:apply
    in
    let pending =
      List.filter_map remaining ~f:(fun eff ->
        if enabled eval eff then Some (eff, lazy (probe eff)) else None)
    in
    match pending with
    | [] -> eval
    | [ (_, next) ] -> Lazy.force next
    | first :: _ ->
      let depends_on (eff : Continuous_effect.t) ((other : Continuous_effect.t), next) =
        if Effect_id.equal eff.id other.id
        then false
        else
          match eff.filter with
          | Any | Self | Attached_to_source | Paired_with_source | Specific _ | Resolved_group _ ->
            (* These selectors use only identities and links. The only
               possible dependency is removal of the source ability. *)
            eff.from_static_ability
            && (match other.modification with
                | Become_basic_land _ | Remove_all_abilities -> not (enabled (Lazy.force next) eff)
                | _ -> false)
          | filter when changes_only_pt other.modification && filter_ignores_pt filter ->
            (* Layer 7 cannot disable a source, and this selector cannot
               observe the change. The reverse dependency is still checked. *)
            false
          | _ ->
            let after = Lazy.force next in
            let projected = world after in
            not (enabled after eff)
            || Map.existsi eval ~f:(fun ~key:id ~data:ev ->
                 not (Bool.equal (matches before eff id ev) (matches projected eff id (Map.find_exn after id))))
      in
      (* Timestamp order also breaks dependency loops (CR 613.8b). *)
      let chosen, next =
        List.find pending ~f:(fun (eff, _) -> not (List.exists pending ~f:(depends_on eff)))
        |> Option.value ~default:first
      in
      let rest = List.filter_map pending ~f:(fun (eff, _) ->
        Option.some_if (not (Effect_id.equal eff.id chosen.id)) eff)
      in
      loop (Lazy.force next) rest
  in
  loop eval_map (List.sort effects ~compare:compare_by_timestamp)
;;

let evaluate_battlefield
  ~(ctx : Eval_context.t)
  ~(objects : Cr_object.t list)
  ~(active_effects : Continuous_effect.t list)
  ~static_layer_mask
  ~static_effects_for_layer
  =
  let apply_modification = apply_modification ~extra_defs:ctx.extra_defs in
  let bf_objects =
    List.filter objects ~f:(fun o ->
      Zone.equal o.zone Battlefield && not o.phased_out)
  in
  let num_layers = 10 in
  let floating_by_layer = Array.create ~len:num_layers [] in
  let any_floating = ref false in
  List.iter active_effects ~f:(fun e ->
    let li = Layer.to_int (Modification.layer e.modification) in
    floating_by_layer.(li) <- e :: floating_by_layer.(li);
    any_floating := true);
  for li = 0 to num_layers - 1 do
    match floating_by_layer.(li) with
    | [] | [ _ ] -> ()
    | xs -> floating_by_layer.(li) <- List.rev xs
  done;
  let static_sources_by_layer = Array.create ~len:num_layers [] in
  let any_static = ref false in
  let init_eval =
    List.fold bf_objects ~init:Ids.Card_instance_id.Map.empty ~f:(fun acc obj ->
      let face = Cr_object.current_face obj in
      let def = Cr_card_dsl.rules_for_face ~extra_defs:ctx.extra_defs face in
      let mask = static_layer_mask ~obj ~def in
      if mask <> 0
      then (
        any_static := true;
        let rec add_bits m li =
          if m <> 0
          then (
            if m land 1 <> 0
            then static_sources_by_layer.(li) <- (obj, def) :: static_sources_by_layer.(li);
            add_bits (m lsr 1) (li + 1))
        in
        add_bits mask 0);
      let base = base_characteristics_with_def ~def ~face obj in
      Map.set acc ~key:obj.id ~data:base)
  in
  let apply_pt_counters eval_map =
    List.fold bf_objects ~init:eval_map ~f:(fun acc obj ->
      if Map.is_empty obj.counters
      then acc
      else (
        let plus = Cr_object.counter_count obj Plus_one in
        let minus = Cr_object.counter_count obj Minus_one in
        let net = plus - minus in
        if net = 0
        then acc
        else
          Map.change acc obj.id ~f:(function
            | None -> None
            | Some cur_eval ->
              Some (apply_modification ~obj cur_eval (Modify_pt (net, net))))))
  in
  if (not !any_floating) && not !any_static
  then apply_pt_counters init_eval
  else (
    for li = 0 to num_layers - 1 do
      match static_sources_by_layer.(li) with
      | [] | [ _ ] -> ()
      | xs -> static_sources_by_layer.(li) <- List.rev xs
    done;
    let obj_map =
      List.fold bf_objects ~init:Ids.Card_instance_id.Map.empty ~f:(fun acc o ->
        Map.set acc ~key:o.id ~data:o)
    in
    let world eval_map =
      ctx.world.with_battlefield
        (lazy
          (Map.to_alist eval_map
           |> List.map ~f:(fun (id, ev) -> Map.find_exn obj_map id, ev)))
    in
    let rebuild_static_sources_after_copy eval_map =
      for li = 1 to num_layers - 1 do
        static_sources_by_layer.(li) <- []
      done;
      List.iter bf_objects ~f:(fun obj ->
        let (ev : Evaluated_characteristics.t) = Map.find_exn eval_map obj.id in
        let def = Cr_card_dsl.rules_for_face ~extra_defs:ctx.extra_defs ev.face in
        let mask = static_layer_mask ~obj ~def lsr 1 in
        if mask <> 0
        then (
          let rec add_bits m li =
            if m <> 0
            then (
              if m land 1 <> 0
              then
                static_sources_by_layer.(li) <- (obj, def) :: static_sources_by_layer.(li);
              add_bits (m lsr 1) (li + 1))
          in
          add_bits mask 1));
      for li = 1 to num_layers - 1 do
        match static_sources_by_layer.(li) with
        | [] | [ _ ] -> ()
        | xs -> static_sources_by_layer.(li) <- List.rev xs
      done
    in
    let apply_layer
      (eval_map : Evaluated_characteristics.t Ids.Card_instance_id.Map.t)
      (layer : Layer.t)
      =
      let li = Layer.to_int layer in
      let floating_effs = floating_by_layer.(li) in
      let static_sources = static_sources_by_layer.(li) in
      let after_effs =
        if List.is_empty floating_effs && List.is_empty static_sources
        then eval_map
        else (
          let layer_ctx = { ctx with world = world eval_map } in
          let static_effs =
            match static_sources with
            | [] -> []
            | _ ->
              List.concat_map static_sources ~f:(fun (obj, def) ->
                let source = Map.find_exn eval_map obj.id in
                if source.abilities_removed
                then []
                else
                  static_effects_for_layer
                    ~ctx:layer_ctx
                    ~obj
                    ~def
                    ~source
                    ~layer)
          in
          let combined =
            match static_effs, floating_effs with
            | [], xs | xs, [] -> xs
            | xs, ys -> xs @ ys
          in
          if List.is_empty combined
          then eval_map
          else
            apply_in_dependency_order
              ~obj_map
              ~world
              ~apply_modification
              eval_map
              combined)
      in
      if Layer.equal layer L1_copy
         && (not (phys_equal after_effs eval_map))
         && List.exists bf_objects ~f:(fun obj ->
              let (before_ev : Evaluated_characteristics.t) = Map.find_exn eval_map obj.id in
              let (after_ev : Evaluated_characteristics.t) = Map.find_exn after_effs obj.id in
              not (phys_equal before_ev.face after_ev.face))
      then rebuild_static_sources_after_copy after_effs;
      (* In Layer 7c, also apply +1/+1 and -1/-1 counters on each creature! *)
      if Layer.equal layer L7c_modify_pt then apply_pt_counters after_effs else after_effs
    in
    List.fold Layer.all ~init:init_eval ~f:apply_layer)
;;

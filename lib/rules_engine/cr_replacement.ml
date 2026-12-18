open! Core
open Quadrille_protocol
open Cr_types

module Event_kind = struct
  type t =
    | Gain_life of
        { seat : Seat.t
        ; amount : int
        }
    | Lose_life of
        { seat : Seat.t
        ; amount : int
        }
    | Deal_damage of
        { source_id : Ids.Card_instance_id.t option
        ; target : Action.Target.t
        ; amount : int
        ; is_combat : bool
        }
    | Enters_battlefield of
        { obj_id : Ids.Card_instance_id.t
        ; controller : Seat.t
        ; types : Card.Card_type.t list
        ; tapped : bool
        ; extra_counters : (Counter_kind.t * int) list
        }
    | Zone_change of
        { obj_id : Ids.Card_instance_id.t
        ; owner : Seat.t
        ; is_commander : bool
        ; from_zone : Zone.t
        ; to_zone : Zone.t
        }
    | Untap_permanent of
        { obj_id : Ids.Card_instance_id.t
        ; controller : Seat.t
        ; is_untap_step : bool
        ; stun_counters : int
        }
    | Extra_turn of { seat : Seat.t }
  [@@deriving sexp, compare, equal]

  let affected_seat = function
    | Gain_life { seat; _ } -> seat
    | Lose_life { seat; _ } -> seat
    | Deal_damage { target; _ } ->
      (match target with
       | Player s -> s
       | Permanent _ | Stack_item _ -> Seat.Seat_0)
    | Enters_battlefield { controller; _ } -> controller
    | Zone_change { owner; _ } -> owner
    | Untap_permanent { controller; _ } -> controller
    | Extra_turn { seat } -> seat
  ;;
end

module Side_effect = struct
  type t =
    | Remove_stun_counter of Ids.Card_instance_id.t
    | Transfer_control_to_opponent of Ids.Card_instance_id.t
    | Draw_for_prevented_damage of
        { attacker_controller : Seat.t
        ; defender : Seat.t
        ; amount : int
        }
    | Pay_life_for_untapped_etb of
        { seat : Seat.t
        ; amount : int
        }
  [@@deriving sexp, compare, equal]
end

module Rule = struct
  type kind =
    | Double_life_gain of { seat : Seat.t }
    | Bonus_life_gain of
        { seat : Seat.t
        ; bonus : int
        }
    | Prevent_life_change of { seat : Seat.t }
    | Prevent_all_damage_to_player of { seat : Seat.t }
    | Prevent_all_combat_damage
    | Prevent_damage_to_object_and_donate of { obj_id : Ids.Card_instance_id.t }
    | Prevent_combat_damage_from_object_and_draw of
        { obj_id : Ids.Card_instance_id.t
        ; controller : Seat.t
        }
    | Opponents_creatures_enter_tapped of { controller : Seat.t }
    | Opponents_artifacts_and_creatures_enter_tapped of { controller : Seat.t }
    | Self_enters_tapped of { obj_id : Ids.Card_instance_id.t }
    | Self_enters_with_counters of
        { obj_id : Ids.Card_instance_id.t
        ; kind : Counter_kind.t
        ; count : int
        }
    | Self_enters_under_opponent_control of
        { obj_id : Ids.Card_instance_id.t
        ; new_controller : Seat.t
        }
    | Replace_graveyard_with_exile_all
    | Replace_object_gy_with_exile of { obj_id : Ids.Card_instance_id.t }
    | Exile_on_leaving_stack of { obj_id : Ids.Card_instance_id.t }
    | Commander_hand_or_library_to_cz
    | Stun_counter_replaces_untap
    | Skip_untap_step_for_object of { obj_id : Ids.Card_instance_id.t }
    | Skip_opponent_extra_turns of { controller : Seat.t }
  [@@deriving sexp, compare, equal]

  type t =
    { id : Effect_id.t
    ; label : string
    ; kind : kind
    }
  [@@deriving sexp, compare, equal]
end

module Outcome = struct
  type t =
    | Proceed of
        { event : Event_kind.t
        ; applied_labels : string list
        ; side_effects : Side_effect.t list
        }
    | Prevented of
        { applied_labels : string list
        ; side_effects : Side_effect.t list
        }
  [@@deriving sexp, compare, equal]
end

type step_outcome =
  | Modified of Event_kind.t * Side_effect.t list
  | Halted of Side_effect.t list

let try_apply_rule (rule : Rule.t) (ev : Event_kind.t) : step_outcome option =
  match rule.kind, ev with
  | Prevent_life_change { seat = ps }, Gain_life { seat; _ }
    when Seat.equal ps seat -> Some (Halted [])
  | Prevent_life_change { seat = ps }, Lose_life { seat; _ }
    when Seat.equal ps seat -> Some (Halted [])
  | Double_life_gain { seat = ds }, Gain_life { seat; amount }
    when Seat.equal ds seat && amount > 0 ->
    Some (Modified (Gain_life { seat; amount = amount * 2 }, []))
  | Bonus_life_gain { seat = bs; bonus }, Gain_life { seat; amount }
    when Seat.equal bs seat && amount > 0 ->
    Some (Modified (Gain_life { seat; amount = amount + bonus }, []))
  | Prevent_all_damage_to_player { seat = ps }, Deal_damage { target = Player ts; amount; _ }
    when Seat.equal ps ts && amount > 0 -> Some (Halted [])
  | Prevent_all_combat_damage, Deal_damage { is_combat = true; amount; _ }
    when amount > 0 -> Some (Halted [])
  | ( Prevent_damage_to_object_and_donate { obj_id }
    , Deal_damage { target = Permanent tid; amount; _ } )
    when Ids.Card_instance_id.equal obj_id tid && amount > 0 ->
    Some (Halted [ Transfer_control_to_opponent obj_id ])
  | ( Prevent_combat_damage_from_object_and_draw { obj_id; controller }
    , Deal_damage { source_id = Some sid; target = Player defender; amount; is_combat = true } )
    when Ids.Card_instance_id.equal obj_id sid && amount > 0 ->
    Some
      (Halted
         [ Draw_for_prevented_damage
             { attacker_controller = controller; defender; amount = amount / 2 }
         ])
  | ( Opponents_creatures_enter_tapped { controller = aura_ctrl }
    , Enters_battlefield ({ controller; types; tapped = false; _ } as etb) )
    when (not (Seat.equal aura_ctrl controller))
         && List.mem types Creature ~equal:Card.Card_type.equal ->
    Some (Modified (Enters_battlefield { etb with tapped = true }, []))
  | ( Opponents_artifacts_and_creatures_enter_tapped { controller = aura_ctrl }
    , Enters_battlefield ({ controller; types; tapped = false; _ } as etb) )
    when (not (Seat.equal aura_ctrl controller))
         && (List.mem types Creature ~equal:Card.Card_type.equal
             || List.mem types Artifact ~equal:Card.Card_type.equal) ->
    Some (Modified (Enters_battlefield { etb with tapped = true }, []))
  | Self_enters_tapped { obj_id }, Enters_battlefield ({ obj_id = eid; tapped = false; _ } as etb)
    when Ids.Card_instance_id.equal obj_id eid ->
    Some (Modified (Enters_battlefield { etb with tapped = true }, []))
  | ( Self_enters_with_counters { obj_id; kind; count }
    , Enters_battlefield ({ obj_id = eid; extra_counters; _ } as etb) )
    when Ids.Card_instance_id.equal obj_id eid && count > 0 ->
    Some
      (Modified
         ( Enters_battlefield { etb with extra_counters = (kind, count) :: extra_counters }
         , [] ))
  | ( Self_enters_under_opponent_control { obj_id; new_controller }
    , Enters_battlefield ({ obj_id = eid; _ } as etb) )
    when Ids.Card_instance_id.equal obj_id eid ->
    Some (Modified (Enters_battlefield { etb with controller = new_controller }, []))
  | Replace_graveyard_with_exile_all, Zone_change ({ to_zone = Graveyard; _ } as zc) ->
    Some (Modified (Zone_change { zc with to_zone = Exile }, []))
  | ( Replace_object_gy_with_exile { obj_id }
    , Zone_change ({ obj_id = zid; to_zone = Graveyard; _ } as zc) )
    when Ids.Card_instance_id.equal obj_id zid ->
    Some (Modified (Zone_change { zc with to_zone = Exile }, []))
  | ( Exile_on_leaving_stack { obj_id }
    , Zone_change ({ obj_id = zid; from_zone = Stack; to_zone; _ } as zc) )
    when Ids.Card_instance_id.equal obj_id zid
         && not (Zone.equal to_zone Exile || Zone.equal to_zone Stack) ->
    Some (Modified (Zone_change { zc with to_zone = Exile }, []))
  | ( Commander_hand_or_library_to_cz
    , Zone_change ({ is_commander = true; to_zone = Hand | Library; _ } as zc) ) ->
    (* CR 903.9b: If a commander would be put into its owner's hand or library from
       anywhere, its owner may put it into the command zone instead.
       (Note: Graveyard and Exile use CR 903.9a SBA so 'dies' triggers still fire!) *)
    Some (Modified (Zone_change { zc with to_zone = Command }, []))
  | ( Stun_counter_replaces_untap
    , Untap_permanent { obj_id; stun_counters; _ } )
    when stun_counters > 0 -> Some (Halted [ Remove_stun_counter obj_id ])
  | ( Skip_untap_step_for_object { obj_id }
    , Untap_permanent { obj_id = uid; is_untap_step = true; _ } )
    when Ids.Card_instance_id.equal obj_id uid -> Some (Halted [])
  | Skip_opponent_extra_turns { controller }, Extra_turn { seat }
    when not (Seat.equal controller seat) -> Some (Halted [])
  | _ -> None
;;

(* All currently supported damage-prevention rules stop the hit. Once one
   applies, none of the others can still apply to that hit (CR 616.1f).
   Equivalent effects require no choice. *)
let combat_preventions ~rules ~source_id ~target ~amount =
  let hit = Event_kind.Deal_damage { source_id = Some source_id; target; amount; is_combat = true } in
  List.filter_map rules ~f:(fun rule ->
    match try_apply_rule rule hit with
    | Some (Halted effects) -> Some (rule.label, effects)
    | Some (Modified _) | None -> None)
  |> List.stable_dedup ~compare:(fun (_, a) (_, b) -> List.compare Side_effect.compare a b)
;;

let default_chooser ~affected:_ (applicable : Rule.t list) =
  (* Prefer additive bonuses before doubling for beneficial life-gain, else lowest ID *)
  let priority (r : Rule.t) =
    match r.kind with
    | Bonus_life_gain _ -> 0
    | Double_life_gain _ -> 1
    | _ -> 2
  in
  List.min_elt applicable ~compare:(fun a b ->
    match Int.compare (priority a) (priority b) with
    | 0 -> Int.compare a.id b.id
    | c -> c)
  |> Option.value_exn
;;

let apply ?(choose_next = default_chooser) ~rules event =
  let rec loop ev applied_ids applied_labels side_effects =
    let applicable =
      List.filter rules ~f:(fun (r : Rule.t) ->
        (not (Set.mem applied_ids r.id))
        && Option.is_some (try_apply_rule r ev))
    in
    match applicable with
    | [] ->
      Outcome.Proceed
        { event = ev
        ; applied_labels = List.rev applied_labels
        ; side_effects = List.rev side_effects
        }
    | _ ->
      let chosen =
        match applicable with
        | [ single ] -> single
        | many -> choose_next ~affected:(Event_kind.affected_seat ev) many
      in
      let next_ids = Set.add applied_ids chosen.id in
      let next_labels = chosen.label :: applied_labels in
      (match Option.value_exn (try_apply_rule chosen ev) with
       | Halted sfx ->
         Outcome.Prevented
           { applied_labels = List.rev next_labels
           ; side_effects = List.rev (List.rev_append sfx side_effects)
           }
       | Modified (next_ev, sfx) ->
         loop next_ev next_ids next_labels (List.rev_append sfx side_effects))
  in
  loop event Int.Set.empty [] []
;;

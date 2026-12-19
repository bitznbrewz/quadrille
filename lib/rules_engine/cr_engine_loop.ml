open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval

(* CR 608.2c. Only the running instruction knows the actual trigger amount, event subject,
   chosen X and previous result. Capture the distance to a bound while those inputs are
   available. A new low clears repetition counts on both halves of an alternating cycle. *)
let observe_condition t ~source_id condition ~left ~right =
  match t.resolving_stack_context with
  | Some { resolving = { kind = Triggered _; _ }; _ } ->
    let history = t.loop_history in
    let guard = source_id, condition in
    let distance = Int.abs (left - right) in
    (match List.Assoc.find history.closest guard ~equal:Loop.equal_guard with
     | Some previous when previous <= distance -> ()
     | Some _ | None ->
       let positions =
         List.Assoc.map history.positions ~f:(fun (p : Loop.progress) ->
           { p with repetitions = 0 })
       in
       let closest =
         List.Assoc.add history.closest guard distance ~equal:Loop.equal_guard
       in
       t.loop_history <- { positions; closest })
  | None | Some { resolving = { kind = Spell _ | Activated _; _ }; _ } -> ()
;;

(* CR 603.4 and 608.2a. Intervening conditions and static abilities can terminate the
   cycle before the next instruction gets to run. *)
let guard_distances t eval (obj : Cr_object.t) (ev : Evaluated_characteristics.t) def acc =
  let ctx = lazy (filter_context ~source:obj t ~eval ~controller:ev.controller) in
  let value q = Eval_filter.quantity (force ctx) ~controller:ev.controller q in
  let acc =
    List.fold def.Dsl.Card_def.statics ~init:acc ~f:(fun acc -> function
      | Continuous_grant { cond = Compare (a, _, b); _ } ->
        Int.abs (value a - value b) :: acc
      | _ -> acc)
  in
  List.fold def.triggers ~init:acc ~f:(fun acc tr ->
    match tr.condition with
    | Self_has_at_least_counters (kind, n) | Self_has_fewer_than_counters (kind, n) ->
      Int.abs (n - Cr_object.counter_count obj kind) :: acc
    | _ -> acc)
;;

(* Group interchangeable tokens by their complete evaluated characteristics and tap state.
   Keep individual identities for tokens with text that can participate in the cycle,
   attachments, counters or marked damage. *)
let interchangeable (obj : Cr_object.t) (def : Dsl.Card_def.t) =
  obj.is_token
  && List.is_empty def.triggers
  && List.is_empty def.statics
  && Option.is_none obj.attached_to
  && Option.is_none obj.paired_with
  && Map.is_empty obj.counters
  && obj.damage_marked = 0
;;

let position t (top : stack_item) (tr : pending_trigger) =
  let eval = evaluate_battlefield t in
  let players, remaining =
    Array.fold t.players ~init:([], []) ~f:(fun (players, remaining) p ->
      let mana = p.mana_pool in
      ( (p.alive, List.length p.hand, List.length p.graveyard) :: players
      , p.life
        :: mana.w
        :: mana.u
        :: mana.b
        :: mana.r
        :: mana.g
        :: mana.c
        :: List.length p.library
        :: List.length p.attraction_deck
        :: List.length p.wishboard
        :: p.tickets
        :: p.experience_counters
        :: p.rad_counters
        :: remaining ))
  in
  let permanents, tokens, remaining =
    Map.fold
      eval
      ~init:([], [], remaining)
      ~f:(fun ~key:id ~data:ev (permanents, tokens, remaining) ->
        let obj = obj_exn t id in
        let def = active_rules t ev in
        if interchangeable obj def
        then permanents, (ev, obj.tapped) :: tokens, remaining
        else (
          (* Power belongs to the evaluated creature, not necessarily the trigger source.
             A team-wide -1/-0 can run out of creatures with power four while leaving
             counters and toughness unchanged. *)
          let power = Evaluated_characteristics.effective_power ev in
          let health =
            if Evaluated_characteristics.is_creature ev
            then Evaluated_characteristics.effective_toughness ev - obj.damage_marked
            else Cr_object.counter_count obj Loyalty
          in
          let remaining = Int.max 0 power :: Int.max 0 health :: remaining in
          let remaining =
            match tr.intervening_if with
            | Self_power_below_mana_spent
              when Ids.Card_instance_id.equal tr.source.source_id id ->
              Int.abs (tr.trigger_amount - power) :: remaining
            | _ -> remaining
          in
          let remaining = guard_distances t eval obj ev def remaining in
          let remaining =
            Map.fold obj.counters ~init:remaining ~f:(fun ~key:_ ~data:n acc -> n :: acc)
          in
          let shape =
            { ev with
              base_power = None
            ; base_toughness = None
            ; power = None
            ; toughness = None
            }
          in
          let permanent =
            ( id
            , shape
            , obj.tapped
            , Set.to_list obj.triggered_this_turn
            , Map.keys obj.counters )
          in
          permanent :: permanents, tokens, remaining))
  in
  (* Falling counts can signal resource depletion. Growing counts matter when a rule
     observes a bound, which [observe_condition] tracks separately. *)
  let groups =
    List.sort_and_group tokens ~compare:[%compare: Evaluated_characteristics.t * bool]
  in
  let tokens, remaining =
    List.fold groups ~init:([], remaining) ~f:(fun (tokens, remaining) group ->
      List.hd_exn group :: tokens, List.length group :: remaining)
  in
  ( { Loop.round = t.turn, t.active_seat, t.phase
    ; stack_depth = List.length t.stack
    ; source = top.source_card_id
    ; controller = top.controller
    ; target = top.target
    ; affected = tr.affected_seat
    ; trigger_effect = tr.eff
    ; guard = tr.intervening_if
    ; players
    ; permanents
    ; tokens
    }
  , remaining )
;;

(* Retain each low-water mark so oscillation does not count as progress every other round.
   Repetition remains a safeguard, not a general proof of nontermination. Do not count
   each priority pass as a new round. *)
let observe t =
  match t.stack with
  | ({ kind = Triggered tr; _ } as top) :: _ when t.consecutive_passes = 0 ->
    let key, remaining = position t top tr in
    let history = t.loop_history in
    let repetitions, minima =
      match List.Assoc.find history.positions key ~equal:Loop.equal_key with
      | None -> 0, remaining
      | Some previous ->
        (match List.map2 previous.minima remaining ~f:Int.min with
         | Unequal_lengths -> 0, remaining
         | Ok minima ->
           ( (if List.equal Int.equal previous.minima minima
              then previous.repetitions
              else 0)
           , minima ))
    in
    let progress = { Loop.repetitions = repetitions + 1; minima } in
    let positions = List.Assoc.add history.positions ~equal:Loop.equal_key key progress in
    t.loop_history <- { history with positions };
    if repetitions >= 48 then Some (Hashtbl.hash (Loop.sexp_of_key key)) else None
  | { kind = Triggered _; _ } :: _ -> None
  | [] | { kind = Spell _ | Activated _; _ } :: _ ->
    t.loop_history <- Loop.empty;
    None
;;

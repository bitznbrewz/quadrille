open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
module Z = Zone_frame

type result = (Z.roll * int) option

let roll t sides = Splittable_random.int t.rng ~lo:1 ~hi:sides

(* Activation indices are nonnegative. Reserve a separate slot for the once-per-turn
   modification, shared across changes of controller. *)
let reroll_slot = -1

let ask t seat header options next =
  choose_one ~suspend_sbas:true t seat header options (Zone_choice next);
  None
;;

let base_pt t id =
  Option.bind
    (Map.find (evaluate_battlefield t) id)
    ~f:(fun ev -> Option.both ev.base_power ev.base_toughness)
;;

(* CR 706.2b. Spend rerolls before modifying the surviving result. Offer every applicable
   source at each step so the roller can choose their order, use a different source next,
   or save a once-per-turn ability. *)
let finish t (r : Z.roll) value =
  let r = { r with remaining_results = [ value ] } in
  let label id =
    let shown_id = projected_id t ~viewer:(Some r.roller) id in
    sprintf "%s (#%d)" (Cr_object.name (obj_exn t id)) (Ids.Card_instance_id.to_int shown_id)
  in
  let rerolls =
    List.filter_map r.rerolls ~f:(fun (id, cost) ->
      Option.map (Cr_engine_targeting.solve_mana_cost t r.roller cost) ~f:(fun plan ->
        ( sprintf "Pay %s to reroll with %s" (Cr_mana_cost.to_string cost) (label id)
        , (id, plan) )))
  in
  if not (List.is_empty rerolls)
  then
    ask
      t
      r.roller
      (sprintf "Rolled %d on a d%d" value r.sides)
      ("Keep the result" :: List.map rerolls ~f:fst)
      (Reroll (r, List.map rerolls ~f:snd))
  else (
    let r = { r with rerolls = [] } in
    let exchanges =
      List.concat_map r.exchanges ~f:(fun id ->
        match base_pt t id with
        | None -> []
        | Some (p, toughness) ->
          [ sprintf "Exchange with base power (%d) of %s" p (label id), (id, `Power)
          ; ( sprintf "Exchange with base toughness (%d) of %s" toughness (label id)
            , (id, `Toughness) )
          ])
    in
    if List.is_empty exchanges
    then Some (r, value)
    else
      ask
        t
        r.roller
        (sprintf "Exchange the result %d?" value)
        ("Keep the result" :: List.map exchanges ~f:fst)
        (Exchange_roll (r, List.map exchanges ~f:snd)))
;;

let drop results index = List.filteri results ~f:(fun i _ -> not (Int.equal i index))

let rec apply_ignores t (r : Z.roll) =
  match r.ignores with
  | [] -> finish t r (List.hd_exn r.remaining_results)
  | ignore_by :: ignores ->
    let r = { r with ignores } in
    (match ignore_by with
     | None ->
       (* Equal dice are indistinguishable after the roll. *)
       let low =
         List.min_elt r.remaining_results ~compare:Int.compare |> Option.value_exn
       in
       let index, _ =
         List.findi_exn r.remaining_results ~f:(fun _ n -> Int.equal n low)
       in
       apply_ignores t { r with remaining_results = drop r.remaining_results index }
     | Some chooser ->
       ask
         t
         chooser
         (sprintf "Choose a d%d roll to ignore" r.sides)
         (List.mapi r.remaining_results ~f:(fun i n ->
            sprintf "Ignore %d (die %d)" n (i + 1)))
         (Ignore_roll r))
;;

let roll_all t (r : Z.roll) =
  let rolls = List.init (1 + List.length r.ignores) ~f:(fun _ -> roll t r.sides) in
  apply_ignores t { r with rolls; remaining_results = rolls }
;;

let start t ~roller ~sides purpose =
  let p = player t roller in
  let ignores =
    ref
      (List.filter_map p.ignore_next_roll ~f:(fun s ->
         Option.some_if (still_playing t s) (Some s)))
  in
  p.ignore_next_roll <- [];
  let rerolls = ref []
  and exchanges = ref [] in
  iter_statics t ~eval:(evaluate_battlefield t) ~f:(fun ctx rule ->
    if Seat.equal ctx.controller roller
    then (
      let obj = Option.value_exn ctx.source in
      match rule with
      | Replace `Ignore_lowest -> ignores := None :: !ignores
      | Replace (`Reroll cost)
        when not (List.mem obj.used_abilities reroll_slot ~equal:Int.equal) ->
        rerolls := (obj.id, cost) :: !rerolls
      | Replace (`Exchange_base_pt n) when Int.equal sides n ->
        exchanges := obj.id :: !exchanges
      | _ -> ()));
  let r : Z.roll =
    { roller
    ; sides
    ; purpose
    ; ignores = !ignores
    ; rolls = []
    ; remaining_results = []
    ; rerolls = !rerolls
    ; exchanges = !exchanges
    }
  in
  match r.ignores with
  | first :: rest when List.exists rest ~f:(Fn.non (Option.equal Seat.equal first)) ->
    let n = List.length r.ignores in
    choose
      t
      ~suspend_sbas:true
      roller
      "Order dice to ignore, first to last"
      ~min:n
      ~max:n
      (List.map r.ignores ~f:(function
        | None -> "Ignore the lowest"
        | Some seat -> Seat.to_string seat ^ " chooses a die to ignore"))
      (Zone_choice (Roll_order r));
    None
  | _ -> roll_all t r
;;

let resume t ~pay ~add_effects (choice : Z.choice) indices =
  let i = List.hd_exn indices in
  match choice with
  | Roll_order r -> roll_all t { r with ignores = select r.ignores indices }
  | Ignore_roll r ->
    apply_ignores t { r with remaining_results = drop r.remaining_results i }
  | Reroll (r, plans) ->
    if Int.equal i 0
    then finish t { r with rerolls = [] } (List.hd_exn r.remaining_results)
    else (
      let id, plan = List.nth_exn plans (i - 1) in
      let obj = obj_exn t id in
      obj.used_abilities <- reroll_slot :: obj.used_abilities;
      pay t r.roller plan;
      let value = roll t r.sides in
      let rerolls = List.Assoc.remove r.rerolls id ~equal:Ids.Card_instance_id.equal in
      finish t { r with rerolls; rolls = r.rolls @ [ value ] } value)
  | Exchange_roll (r, choices) ->
    let value = List.hd_exn r.remaining_results in
    if Int.equal i 0
    then Some (r, value)
    else (
      let id, stat = List.nth_exn choices (i - 1) in
      let obj = obj_exn t id in
      let p, toughness = Option.value_exn (base_pt t id) in
      let exchanges =
        List.filter r.exchanges ~f:(Fn.non (Ids.Card_instance_id.equal id))
      in
      let result =
        match stat with
        | `Power -> p
        | `Toughness -> toughness
      in
      (* CR 707.2. Only the as-enters setting is copiable. Exchanging a subsequent roll
         sets just one base characteristic in layer 7b. *)
      let change : Cr_layers.Continuous_effect.t =
        { id = next_eff_id t
        ; source_id = Some id
        ; source_controller = r.roller
        ; timestamp = next_ts t
        ; duration = Permanent_indefinite
        ; filter = Resolved_group (Ids.Card_instance_id.Map.singleton id obj.timestamp)
        ; modification = Set_base_stat (stat, value)
        ; from_static_ability = false
        }
      in
      add_effects t [ change ];
      finish t { r with exchanges } result)
  | _ -> invalid_arg "Expected a dice choice"
;;

open! Core
open Quadrille_protocol
open Cr_types

module Mana_mode = struct
  type conversion =
    { activation_generic : int
    ; output : [ `All of Mana_symbol.t list | `One of Mana_symbol.t list ]
    }
  [@@deriving sexp, compare, equal]

  type t =
    | Produce_bundle of
        { symbols : Mana_symbol.t list
        ; choice : Mana_symbol.t list (** If nonempty, choose one in addition to [symbols]. *)
        ; life_cost : int
        ; self_damage : int
        ; sacrifice_self : bool
        ; remove_counters : (Counter_kind.t * int) option
        }
    | Convert of conversion
    | Produce_choice of
        { options : Mana_symbol.t list
        ; amount : int
        ; life_cost : int
        ; self_damage : int
        ; sacrifice_self : bool
        ; tap_self : bool
        }
    | Conditional of
        { options : Mana_symbol.t list
        ; spend :
            [ `Cost | `Scry of int | `Ineligible | `Spell of int * Card.Card_type.t list ]
        ; abilities : Ids.Card_instance_id.t list
        }
        (** Keep the cost being paid separate from inputs
            to other mana abilities, including chained Signets. *)
    | Produce_pair of
        { first : Card.Color.t
        ; second : Card.Color.t
        ; activation_generic : int
        ; tap_self : bool
        }
    | Filter_pair of
        { color_a : Card.Color.t
        ; color_b : Card.Color.t
        ; tap_self : bool
        }
    | Nontapping of
        { options : Mana_symbol.t list
        ; amount : int
        ; uses : int
        }
        (** One independent ability per source. Each of [uses] activations
            adds [amount] mana in any combination of [options]. *)
    | Tap_without_symbol of Mana_symbol.t
        (** Tap this permanent as a cost of a mana ability without {T}, e.g. Urza. *)
  [@@deriving sexp, compare, equal]

  let bundle_size symbols choice =
    List.length symbols + Bool.to_int (not (List.is_empty choice))
  ;;
end

module Mana_source = struct
  type t =
    { source_id : Ids.Card_instance_id.t
    ; name : string
    ; modes : Mana_mode.t list
    }
  [@@deriving sexp, compare, equal]

  let simple_land source_id ~name colors =
    { source_id
    ; name
    ; modes =
        [ Produce_choice
            { options = List.map colors ~f:(fun c -> Mana_symbol.Color c)
            ; amount = 1
            ; life_cost = 0
            ; self_damage = 0
            ; sacrifice_self = false
            ; tap_self = true
            }
        ]
    }
  ;;

  let colorless_source source_id ~name ~amount ?(self_damage = 0) () =
    { source_id
    ; name
    ; modes =
        [ Produce_choice
            { options = [ Colorless ]
            ; amount
            ; life_cost = 0
            ; self_damage
            ; sacrifice_self = false
            ; tap_self = true
            }
        ]
    }
  ;;

  let pain_source source_id ~name colors =
    { source_id
    ; name
    ; modes =
        [ Produce_choice
            { options = [ Colorless ]
            ; amount = 1
            ; life_cost = 0
            ; self_damage = 0
            ; sacrifice_self = false
            ; tap_self = true
            }
        ; Produce_choice
            { options = List.map colors ~f:(fun c -> Mana_symbol.Color c)
            ; amount = 1
            ; life_cost = 0
            ; self_damage = 1
            ; sacrifice_self = false
            ; tap_self = true
            }
        ]
    }
  ;;

  let treasure_source source_id =
    { source_id
    ; name = "Treasure"
    ; modes =
        [ Produce_choice
            { options = List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
            ; amount = 1
            ; life_cost = 0
            ; self_damage = 0
            ; sacrifice_self = true
            ; tap_self = true
            }
        ]
    }
  ;;

  let signet_source source_id ~name first second =
    { source_id
    ; name
    ; modes = [ Produce_pair { first; second; activation_generic = 1; tap_self = true } ]
    }
  ;;

  let filter_land_source source_id ~name color_a color_b =
    { source_id
    ; name
    ; modes =
        [ Produce_choice
            { options = [ Colorless ]
            ; amount = 1
            ; life_cost = 0
            ; self_damage = 0
            ; sacrifice_self = false
            ; tap_self = true
            }
        ; Filter_pair { color_a; color_b; tap_self = true }
        ]
    }
  ;;

  let nontapping t =
    List.find_map t.modes ~f:(function
      | Nontapping { options; amount; uses }
        when uses > 0 && amount > 0 && not (List.is_empty options) ->
        Some (options, amount, uses)
      | _ -> None)
  ;;

  let nontapping_output t =
    match nontapping t with None -> 0 | Some (_, amount, uses) -> amount * uses
  ;;

  let max_mana_output t =
    nontapping_output t
    + List.fold t.modes ~init:0 ~f:(fun acc -> function
      | Nontapping _ -> acc
      | Produce_bundle { symbols; choice; _ } -> Int.max acc (Mana_mode.bundle_size symbols choice)
      | Convert { activation_generic; output } ->
        Int.max acc ((match output with `All xs -> List.length xs | `One _ -> 1) - activation_generic)
      | Produce_choice { amount; _ } -> Int.max acc amount
      | Produce_pair { activation_generic; _ } -> Int.max acc (2 - activation_generic)
      | Conditional { spend = `Spell (amount, _); _ } -> Int.max acc amount
      | Filter_pair _ | Conditional _ | Tap_without_symbol _ -> Int.max acc 1)
  ;;
end

module Source_activation = struct
  type tap_cost = No_tap | Tap_symbol | Tap_and_remove of Counter_kind.t * int | Tap_without_symbol
  [@@deriving sexp, compare, equal]

  type t =
    { source_id : Ids.Card_instance_id.t
    ; produced : Mana_symbol.t list
    ; life_cost : int
    ; self_damage : int
    ; sacrifice_self : bool
    ; tap_cost : tap_cost
    ; scry_on_spend : int [@default 0] [@sexp_drop_default.equal]
    }
  [@@deriving sexp, compare, equal]
end

module Payment_plan = struct
  type t =
    { pool_spent : Mana_symbol.t list
    ; activations : Source_activation.t list
    ; delve_exile : Ids.Card_instance_id.t list
    ; improvise_tap : Ids.Card_instance_id.t list
    ; convoke_tap : Ids.Card_instance_id.t list
    ; life_paid : int
    ; self_damage_taken : int
    ; colors_spent : Card.Color.t list
    ; total_mana_spent : int
    ; leftover_to_pool : Mana_symbol.t list
    ; restricted_spent : (Mana_symbol.t * Card.Card_type.t list) list
         [@sexp.default []] [@sexp_drop_default.equal]
    ; restricted_leftover : (Mana_symbol.t * Card.Card_type.t list) list
         [@sexp.default []] [@sexp_drop_default.equal]
    }
  [@@deriving sexp, compare, equal]
end

(* CR 119.4, 601.2g-h and 605.3b. Damaging mana abilities may be
   lethal, but the spell or ability's subsequent life costs must still
   be payable. Life-only mana activations can happen before damage. *)
type payment_priority = Normal | Minimize_payments | Minimize_loss

type improvise_bound = [ `At_least of int | `At_most of int ]

type payment_limits =
  { available : int
  ; due_after_mana : int
  ; restricted_pool : (Mana_symbol.t * Card.Card_type.t list) list
  ; initial : int
  ; damage_loss : Ids.Card_instance_id.t -> int -> int
  ; priority : payment_priority
  ; improvise_bound : improvise_bound option
  ; as_any_color : bool
  ; conversions : (Ids.Card_instance_id.t * Mana_mode.conversion) list
  ; mutable insufficient_life : bool
  }

let activation_loss ~damage_loss (a : Source_activation.t) =
  if a.self_damage = 0 then 0 else damage_loss a.source_id a.self_damage
;;

(* Optimistic bound for the flow network only. Verify actual activations below. *)
let max_mana_life_gain ~damage_loss sources =
  List.sum (module Int) sources ~f:(fun (src : Mana_source.t) ->
    List.fold src.modes ~init:0 ~f:(fun gain -> function
      | Produce_choice { self_damage; _ } | Produce_bundle { self_damage; _ }
        when self_damage > 0 ->
        Int.max gain (-(damage_loss src.source_id self_damage))
      | _ -> gain))
;;

let within_budget budget ~paid ~activations =
  let activation_cost =
    List.sum (module Int) activations ~f:(fun (a : Source_activation.t) -> a.life_cost)
  in
  let pays_later = budget.due_after_mana > 0 || paid > activation_cost in
  let damage =
    List.sum (module Int) activations ~f:(fun a ->
      let loss = activation_loss ~damage_loss:budget.damage_loss a in
      if pays_later then loss else Int.min 0 loss)
  in
  let required = paid + damage + budget.due_after_mana in
  if required > budget.initial then budget.insufficient_life <- true;
  required <= budget.initial
;;

(* A preferred plan can be illegal when it saves a Treasure at the expense
   of life. In a retry, prioritize the remaining life over source preferences.
   Every candidate is checked independently of these heuristic weights. *)
let life_penalty budget id ~amount cost damage =
  match budget.priority with
  | Normal -> (cost + damage) * 100
  | Minimize_payments -> cost * 10_000
  | Minimize_loss ->
    let loss = if damage > 0 then budget.damage_loss id damage else 0 in
    (* Multi-mana activations with a fixed cost are handled separately. *)
    if amount > 1 && loss >= 0 then 0 else (cost + loss) * 10_000
;;

let phyrexian_penalty budget =
  match budget.priority with
  | Normal -> 250
  | Minimize_payments | Minimize_loss -> 20_000
;;

(** Exact integer Min-Cost Max-Flow (SPFA) on a small directed network. *)
module Mcmf = struct
  type edge =
    { to_ : int
    ; rev : int
    ; mutable cap : int
    ; orig_cap : int
    ; cost : int
    }

  type t = { mutable adj : edge list array; mutable n : int }

  let create () = { adj = Array.create ~len:32 []; n = 0 }

  let ensure_cap t idx =
    if idx >= Array.length t.adj
    then (
      let new_len = Int.max (idx + 1) (Array.length t.adj * 2) in
      let next = Array.create ~len:new_len [] in
      Array.blit ~src:t.adj ~src_pos:0 ~dst:next ~dst_pos:0 ~len:(Array.length t.adj);
      t.adj <- next)
  ;;

  let add_node t =
    let id = t.n in
    t.n <- id + 1;
    ensure_cap t id;
    id
  ;;

  let add_edge t ~from ~to_ ~cap ~cost =
    let rev_idx = List.length t.adj.(to_) in
    let fwd_idx = List.length t.adj.(from) in
    let fwd = { to_; rev = rev_idx; cap; orig_cap = cap; cost } in
    let bwd = { to_ = from; rev = fwd_idx; cap = 0; orig_cap = 0; cost = -cost } in
    t.adj.(from) <- fwd :: t.adj.(from);
    t.adj.(to_) <- bwd :: t.adj.(to_);
    fwd
  ;;

  let flow_used e = e.orig_cap - e.cap

  let run t ~src ~sink ~max_flow =
    let n = t.n in
    let adj_arr = Array.init n ~f:(fun u -> Array.of_list (List.rev t.adj.(u))) in
    let inf = 1_000_000_000 in
    let total_flow = ref 0 in
    let total_cost = ref 0 in
    let dist = Array.create ~len:n inf in
    let prev_node = Array.create ~len:n (-1) in
    let prev_edge = Array.create ~len:n (-1) in
    let in_queue = Array.create ~len:n false in
    let q = Queue.create () in
    let continue = ref true in
    while !continue && !total_flow < max_flow do
      Array.fill dist ~pos:0 ~len:n inf;
      Array.fill in_queue ~pos:0 ~len:n false;
      Queue.clear q;
      dist.(src) <- 0;
      in_queue.(src) <- true;
      Queue.enqueue q src;
      while not (Queue.is_empty q) do
        let u = Queue.dequeue_exn q in
        in_queue.(u) <- false;
        let edges = adj_arr.(u) in
        for i = 0 to Array.length edges - 1 do
          let e = edges.(i) in
          if e.cap > 0 && dist.(u) + e.cost < dist.(e.to_)
          then (
            dist.(e.to_) <- dist.(u) + e.cost;
            prev_node.(e.to_) <- u;
            prev_edge.(e.to_) <- i;
            if not in_queue.(e.to_)
            then (
              in_queue.(e.to_) <- true;
              Queue.enqueue q e.to_))
        done
      done;
      if dist.(sink) = inf
      then continue := false
      else (
        let push = ref (max_flow - !total_flow) in
        let v = ref sink in
        while !v <> src do
          let u = prev_node.(!v) in
          let ei = prev_edge.(!v) in
          push := Int.min !push adj_arr.(u).(ei).cap;
          v := u
        done;
        let f = !push in
        v := sink;
        while !v <> src do
          let u = prev_node.(!v) in
          let ei = prev_edge.(!v) in
          let e = adj_arr.(u).(ei) in
          let rev = adj_arr.(e.to_).(e.rev) in
          e.cap <- e.cap - f;
          rev.cap <- rev.cap + f;
          v := u
        done;
        total_flow := !total_flow + f;
        total_cost := !total_cost + (f * dist.(sink)))
    done;
    !total_flow, !total_cost
  ;;
end

let all_symbols =
  [ Mana_symbol.Color W
  ; Color U
  ; Color B
  ; Color R
  ; Color G
  ; Colorless
  ]
;;

let sym_idx = function
  | Mana_symbol.Color W -> 0
  | Color U -> 1
  | Color B -> 2
  | Color R -> 3
  | Color G -> 4
  | Colorless -> 5
;;

let color_idx = function
  | Card.Color.W -> 0
  | U -> 1
  | B -> 2
  | R -> 3
  | G -> 4
;;

(* Count only the flow that pays the spell itself. Mana spent activating a
   Signet or filter, floating leftovers, and non-mana payments (convoke, life,
   delve) must not count toward "mana spent to cast" abilities. *)
let track_payment g final_bus =
  let edges = ref [] in
  let spend sym ~to_ ~cap ~cost =
    let edge = Mcmf.add_edge g ~from:final_bus.(sym) ~to_ ~cap ~cost in
    edges := (sym, edge) :: !edges
  in
  let payment () =
    let spent = Array.create ~len:6 0 in
    List.iter !edges ~f:(fun (sym, edge) ->
      spent.(sym) <- spent.(sym) + Mcmf.flow_used edge);
    ( List.filter Card.Color.all ~f:(fun col -> spent.(color_idx col) > 0)
    , Array.sum (module Int) spent ~f:Fn.id )
  in
  spend, payment
;;

(** Only 0-cost direct colored mana sources can be reserved standalone for [leave_open].
    Unpowered Signets and Filter lands cannot produce colored mana without external input. *)
let can_reserve_color (src : Mana_source.t) (col : Card.Color.t) =
  List.exists src.modes ~f:(function
    | Produce_choice { options; amount; _ } ->
      amount > 0 && List.mem options (Mana_symbol.Color col) ~equal:Mana_symbol.equal
    | Produce_pair { first; second; activation_generic = 0; _ } ->
      Card.Color.equal first col || Card.Color.equal second col
    | Conditional { options; spend = `Scry _; _ } ->
      List.mem options (Color col) ~equal:Mana_symbol.equal
    | Conditional _ -> false
    | Tap_without_symbol sym -> Mana_symbol.equal sym (Color col)
    | Produce_bundle { symbols; choice; _ } -> List.mem (symbols @ choice) (Color col) ~equal:Mana_symbol.equal
    | Convert _ | Produce_pair _ | Filter_pair _ | Nontapping _ -> false)
;;

type signet_info =
  { src : Mana_source.t
  ; first : Card.Color.t
  ; second : Card.Color.t
  ; activation_generic : int
  ; tap_self : bool
  }

type filter_info =
  { src : Mana_source.t
  ; color_a : Card.Color.t
  ; color_b : Card.Color.t
  ; tap_self : bool
  }

type transformer_stage =
  | Signets of signet_info list
  | Filter of filter_info
  | Conversion of Ids.Card_instance_id.t * Mana_mode.conversion

type filter_order_mode =
  | Unlayered
  | Signet_first_check
  | Layered of transformer_stage list

let signet_group = function [] -> [] | ss -> [ Signets ss ]
let filter_stages fs = List.map fs ~f:(fun f -> Filter f)

(* CR 605.3. The first Signet has an input from an earlier stage. For
   the remaining inputs, assign the flow by color to available outputs.
   An activation supplying at least one input can run without reducing
   the stock of mana earmarked for this group. Keep the original order
   whenever it works, otherwise run those suppliers first. *)
let order_signets records inputs =
  if Array.is_empty inputs then records
  else (
    let fuel = Array.map inputs ~f:Mcmf.flow_used in
    let supplies color edge =
      let i = color_idx color in
      if fuel.(i) = 0 || Mcmf.flow_used edge = 0 then 0
      else (fuel.(i) <- fuel.(i) - 1; 1)
    in
    let annotated =
      List.map records ~f:(fun ((s, a, b) as record) ->
        let first = supplies s.first a in
        record, first + supplies s.second b)
    in
    let initial = 1 + Array.sum (module Int) fuel ~f:Fn.id in
    let rec executable available = function
      | [] -> true
      | (_, supplied) :: tl -> available > 0 && executable (available - 1 + supplied) tl
    in
    if executable initial annotated then records
    else (
      let suppliers, rest = List.partition_tf annotated ~f:(fun (_, n) -> n > 0) in
      List.map (suppliers @ rest) ~f:fst))
;;

let extract_signets (sources : Mana_source.t list) =
  List.filter_map sources ~f:(fun src ->
    List.find_map src.modes ~f:(function
      | Produce_pair { first; second; activation_generic; tap_self } when activation_generic > 0 ->
        Some { src; first; second; activation_generic; tap_self }
      | _ -> None))
;;

let extract_filters (sources : Mana_source.t list) =
  List.filter_map sources ~f:(fun src ->
    List.find_map src.modes ~f:(function
      | Filter_pair { color_a; color_b; tap_self } -> Some { src; color_a; color_b; tap_self }
      | _ -> None))
;;

(* A free pair is a direct source, not a Signet. Each color has its own
   capacity of one. Any unspent symbol must float in its actual color. *)
type direct_output =
  | Flexible of Mana_symbol.t list
  | Cost_only of Mana_symbol.t list * int
  | Spell_only of Mana_symbol.t * Card.Card_type.t list
  | Ability_only of Mana_symbol.t list * Ids.Card_instance_id.t list
  | Bundle of { fixed : Mana_symbol.t list; choice : Mana_symbol.t list }

let symbols = function
  | Spell_only (symbol, _) -> [ symbol ]
  | Flexible choices | Cost_only (choices, _) | Ability_only (choices, _) -> choices
  | Bundle { fixed; choice } -> fixed @ choice
;;

let production_edges g ~from ~bus output amount =
  let edges from cap syms =
    List.map syms ~f:(fun sym ->
      sym, Mcmf.add_edge g ~from ~to_:bus.(sym_idx sym) ~cap ~cost:0)
  in
  match output with
  | Bundle { fixed; choice } ->
    let base = edges from 1 fixed in
    if List.is_empty choice then base
    else (
      let select = Mcmf.add_node g in
      ignore (Mcmf.add_edge g ~from ~to_:select ~cap:1 ~cost:0 : Mcmf.edge);
      base @ edges select 1 choice)
  | Flexible _ | Cost_only _ | Spell_only _ | Ability_only _ ->
    edges from amount (symbols output)
;;

let unused_mana output ~amount used =
  match output, used with
  | Bundle { fixed; choice }, _ ->
    (* Fixed and flexible production of the same symbol are interchangeable.
       Consume fixed units first, leaving exactly one choice if unused. *)
    let remaining, choice =
      List.fold used ~init:(fixed, choice) ~f:(fun (remaining, choice) sym ->
        match List.findi remaining ~f:(fun _ -> Mana_symbol.equal sym) with
        | None ->
          assert (List.mem choice sym ~equal:Mana_symbol.equal);
          remaining, []
        | Some (i, _) -> List.filteri remaining ~f:(fun j _ -> i <> j), choice)
    in
    remaining @ Option.to_list (List.hd choice)
  | (Cost_only _ | Ability_only _), _ -> []
  | Spell_only (symbol, _), _ ->
    List.init (amount - List.length used) ~f:(fun _ -> symbol)
  | Flexible choices, _ ->
    List.init (Int.max 0 (amount - List.length used)) ~f:(fun _ -> List.hd_exn choices)
;;

(* CR 106.12. Both kinds of tap consume the same resource. Carry the
   chosen cost through the flow graph, even for identical outputs. *)
let own_tap_cost tap_self = if tap_self then Source_activation.Tap_symbol else No_tap

let requires_tap = function
  | Source_activation.No_tap -> false
  | Tap_symbol | Tap_and_remove _ | Tap_without_symbol -> true
;;

let direct_modes (src : Mana_source.t) =
  let mode (m : Mana_mode.t) = match m with
    | Produce_choice { options; amount; life_cost; self_damage; sacrifice_self; tap_self }
      when amount > 0 && not (List.is_empty options) ->
      Some (Flexible options, amount, life_cost, self_damage, sacrifice_self, own_tap_cost tap_self)
    | Produce_pair { first; second; activation_generic = 0; tap_self } ->
      Some (Bundle { fixed = [ Color first; Color second ]; choice = [] }, 2, 0, 0, false, own_tap_cost tap_self)
    | Produce_bundle { symbols; choice; life_cost; self_damage; sacrifice_self; remove_counters } ->
      let tap = match remove_counters with
        | None -> Source_activation.Tap_symbol
        | Some (kind, n) -> Tap_and_remove (kind, n)
      in
      let amount = Mana_mode.bundle_size symbols choice in
      Option.some_if (amount > 0)
        (Bundle { fixed = symbols; choice }, amount, life_cost, self_damage, sacrifice_self, tap)
    | Tap_without_symbol sym ->
      Some (Flexible [ sym ], 1, 0, 0, false, Source_activation.Tap_without_symbol)
    | _ -> None
  in
  List.concat_map src.modes ~f:(function
    | Conditional { options; spend; abilities } ->
      let one output = output, 1, 0, 0, false, Source_activation.Tap_symbol in
      let direct = match spend with
        | `Cost | `Spell (1, _) -> [ one (Cost_only (options, 0)) ]
        | `Spell (amount, types) ->
          (* One activation makes a single color, never a split payment. *)
          List.map options ~f:(fun symbol ->
            Spell_only (symbol, types), amount, 0, 0, false, Source_activation.Tap_symbol)
        | `Scry n -> [ one (Cost_only (options, n)) ]
        | `Ineligible -> []
      in
      if List.is_empty abilities then direct else one (Ability_only (options, abilities)) :: direct
    | m -> Option.to_list (mode m))
;;

(* CR 107.4e, 118.13. A player can choose the black half of a hybrid
   symbol and apply K'rrik. Each symbol can spend at most two life. *)
let has_black (a, b) = Card.Color.equal a B || Card.Color.equal b B

let life_symbol_count (cost : Cr_mana_cost.t) ~krrik_active =
  List.length cost.phyrexian
  + if krrik_active
    then List.count cost.colored ~f:(Card.Color.equal B)
         + List.count cost.hybrid ~f:has_black
         + List.count cost.colorless_hybrid ~f:(Card.Color.equal B)
    else 0
;;

(** Build a flow network for one choice of direct modes and transformer
    order. Life costs are checked after reconstructing activations. *)
let solve_network
  ~(pool : Mana_pool.t)
  ~(sources : Mana_source.t list)
  ~(active_signets : signet_info list)
  ~(active_filters : filter_info list)
  ~(filter_mode : filter_order_mode)
  ~(cost : Cr_mana_cost.t)
  ~(generic_needed : int)
  ~(leave_open : Card.Color.t list)
  ~budget
  ~(max_phy_life_pips : int)
  ~(forbid_one_life_sources : bool)
  ~(krrik_active : bool)
  ~(delve_cards : Ids.Card_instance_id.t list)
  ~(improvise_artifacts : Ids.Card_instance_id.t list)
  ~(convoke_creatures : (Ids.Card_instance_id.t * Card.Color.t list) list)
  ~mode_choices
  : (Payment_plan.t * int * bool) option
  =
  let g = Mcmf.create () in
  let src_n = Mcmf.add_node g in
  let sink_n = Mcmf.add_node g in
  let stages, num_layers =
    match filter_mode with
    | Unlayered | Signet_first_check ->
      let stages =
        signet_group active_signets @ filter_stages active_filters
        @ List.map budget.conversions ~f:(fun (id, conversion) -> Conversion (id, conversion))
      in
      stages, (if List.is_empty stages then 1 else 2)
    | Layered stages -> stages, 1 + List.length stages
  in
  let bus = Array.init num_layers ~f:(fun _ -> Array.init 6 ~f:(fun _ -> Mcmf.add_node g)) in
  let final_bus = bus.(num_layers - 1) in
  (* A marked or restricted unit must enter the graph at the actual
     consumer. Feeding a transformer is not spending its input on a spell. *)
  let cost_bus =
    if num_layers = 1 ||
       (List.is_empty budget.restricted_pool && not (List.exists sources ~f:(fun src ->
         List.exists src.modes ~f:(function Conditional _ -> true | _ -> false))))
    then final_bus
    else Array.map final_bus ~f:(fun from ->
      let to_ = Mcmf.add_node g in
      ignore (Mcmf.add_edge g ~from ~to_ ~cap:Int.max_value ~cost:0 : Mcmf.edge);
      to_)
  in
  let ability_inputs = ref [] in
  let spend, payment = track_payment g cost_bus in
  (* CR 609.4. Route actual mana to colored requirements, never to a
     colorless requirement. Keep the original color for spend triggers. *)
  let spend_colored index ~to_ ~cap =
    if budget.as_any_color && index <> 5 then
      for sym = 0 to 5 do spend sym ~to_ ~cap ~cost:0 done
    else spend index ~to_ ~cap ~cost:0
  in
  (* Carrying mana between activation stages consumes no resource.
     Source capacities and the requested flow already bound these edges. *)
  for l = 0 to num_layers - 2 do
    for s = 0 to 5 do
      ignore (Mcmf.add_edge g ~from:bus.(l).(s) ~to_:bus.(l + 1).(s) ~cap:Int.max_value ~cost:0 : Mcmf.edge)
    done
  done;
  let total_demand = ref 0 in
  (* Partition cost.colored into normal colored pips vs K'rrik Phyrexian {B} pips *)
  let fixed_syms = ref (List.init cost.colorless ~f:(fun _ -> Mana_symbol.Colorless)) in
  let phy_cols = ref cost.phyrexian in
  List.iter cost.colored ~f:(fun c ->
    if krrik_active && Card.Color.equal c B
    then phy_cols := B :: !phy_cols
    else fixed_syms := Mana_symbol.Color c :: !fixed_syms);
  (* Fixed colored / colorless sinks *)
  let req_counts = Array.create ~len:6 0 in
  List.iter !fixed_syms ~f:(fun s ->
    let idx = sym_idx s in
    req_counts.(idx) <- req_counts.(idx) + 1);
  let spell_sym_sinks = Array.init 6 ~f:(fun _ -> Mcmf.add_node g) in
  for s = 0 to 5 do
    if req_counts.(s) > 0
    then (
      spend_colored s ~to_:spell_sym_sinks.(s) ~cap:req_counts.(s);
      ignore (Mcmf.add_edge g ~from:spell_sym_sinks.(s) ~to_:sink_n ~cap:req_counts.(s) ~cost:0 : Mcmf.edge);
      total_demand := !total_demand + req_counts.(s))
  done;
  (* Hybrid sinks (directly in network — zero 2^H branching!) *)
  let hybrid_sink first second =
    let node = Mcmf.add_node g in
    let index = color_idx first in
    spend_colored index ~to_:node ~cap:1;
    if not (budget.as_any_color || index = sym_idx second)
    then spend (sym_idx second) ~to_:node ~cap:1 ~cost:0;
    ignore (Mcmf.add_edge g ~from:node ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
    total_demand := !total_demand + 1;
    (* Convoke and K'rrik can use only the colored halves. *)
    let colors = match second with Colorless -> [ first ] | Color c -> [ first; c ] in
    colors, node
  in
  let hybrid_sinks =
    List.map cost.hybrid ~f:(fun (a, b) -> hybrid_sink a (Color b))
    @ List.map cost.colorless_hybrid ~f:(fun c -> hybrid_sink c Colorless)
  in
  (* Phyrexian + K'rrik sinks (directly in network — zero 2^P branching!) *)
  let phy_life_cap = Int.max 0 (Int.min max_phy_life_pips (budget.available / 2)) in
  let phy_life_node = Mcmf.add_node g in
  if phy_life_cap > 0
  then ignore (Mcmf.add_edge g ~from:src_n ~to_:phy_life_node ~cap:phy_life_cap ~cost:0 : Mcmf.edge);
  let phy_life_edges = ref [] in
  let add_life_option to_ =
    if phy_life_cap > 0
    then (
      let edge = Mcmf.add_edge g ~from:phy_life_node ~to_ ~cap:1 ~cost:(phyrexian_penalty budget) in
      phy_life_edges := edge :: !phy_life_edges)
  in
  (* The same one-unit hybrid sink accepts either color or a life payment.
     Only the two mana edges above contribute to colors spent. *)
  if krrik_active
  then List.iter hybrid_sinks ~f:(fun (colors, node) ->
    if List.mem colors B ~equal:Card.Color.equal then add_life_option node);
  let phy_sinks =
    List.map !phy_cols ~f:(fun col ->
      let pnode = Mcmf.add_node g in
      spend_colored (color_idx col) ~to_:pnode ~cap:1;
      add_life_option pnode;
      ignore (Mcmf.add_edge g ~from:pnode ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
      total_demand := !total_demand + 1;
      col, pnode)
  in
  (* Keep artifact taps together when proving the range of a payment
     prompt. The lower bound is a demand only improvise can satisfy. The
     remaining taps share the ordinary generic sink up to the upper bound.
     This respects both mana-producing artifacts and shared tap costs. *)
  let generic_sink = Mcmf.add_node g in
  let min_taps, max_taps =
    match budget.improvise_bound with
    | None -> 0, generic_needed
    | Some (`At_most n) -> 0, Int.min n generic_needed
    | Some (`At_least n) -> n, generic_needed
  in
  let improvise_sink =
    if min_taps = 0 && max_taps = generic_needed then generic_sink
    else (
      let node = Mcmf.add_node g in
      ignore (Mcmf.add_edge g ~from:node ~to_:sink_n ~cap:min_taps ~cost:0 : Mcmf.edge);
      ignore (Mcmf.add_edge g ~from:node ~to_:generic_sink ~cap:(max_taps - min_taps) ~cost:0 : Mcmf.edge);
      node)
  in
  if generic_needed > 0
  then (
    for s = 0 to 5 do
      let c = if s = 5 then 0 else 1 in
      spend s ~to_:generic_sink ~cap:generic_needed ~cost:c
    done;
    ignore (Mcmf.add_edge g ~from:generic_sink ~to_:sink_n ~cap:(generic_needed - min_taps) ~cost:0 : Mcmf.edge);
    total_demand := !total_demand + generic_needed);
  (* Leave-open sinks *)
  let lo_counts = Array.create ~len:5 0 in
  List.iter leave_open ~f:(fun col ->
    let ci = color_idx col in
    lo_counts.(ci) <- lo_counts.(ci) + 1);
  let leave_open_sinks = Array.init 5 ~f:(fun _ -> Mcmf.add_node g) in
  for c = 0 to 4 do
    if lo_counts.(c) > 0
    then (
      ignore (Mcmf.add_edge g ~from:leave_open_sinks.(c) ~to_:sink_n ~cap:lo_counts.(c) ~cost:0 : Mcmf.edge);
      total_demand := !total_demand + lo_counts.(c))
  done;
  (* Floating mana pool enters Wave 0 (cost = 0) *)
  let restricted_edges =
    List.map budget.restricted_pool ~f:(fun ((symbol, _) as mana) ->
      mana, Mcmf.add_edge g ~from:src_n ~to_:cost_bus.(sym_idx symbol) ~cap:1 ~cost:0)
  in
  let pool_edges =
    List.filter_map all_symbols ~f:(fun sym ->
      let avail = Mana_pool.get pool sym in
      if avail > 0
      then Some (sym, Mcmf.add_edge g ~from:src_n ~to_:bus.(0).(sym_idx sym) ~cap:avail ~cost:0)
      else None)
  in
  (* Active transformers *)
  let active_sig_ids =
    List.map active_signets ~f:(fun s -> s.src.source_id) |> Ids.Card_instance_id.Set.of_list
  in
  let active_flt_ids =
    List.map active_filters ~f:(fun f -> f.src.source_id) |> Ids.Card_instance_id.Set.of_list
  in
  let active_tr_ids = Set.union active_sig_ids active_flt_ids in
  let add_signets ~input ~output ss =
    let payment layer cap =
      if cap = 0 then [||]
      else (
        let node = Mcmf.add_node g in
        let group = List.map ss ~f:(fun (s : signet_info) -> s.src.source_id) in
        ability_inputs := (group, Fn.const true, node) :: !ability_inputs;
        let edges = Array.map bus.(layer) ~f:(fun from ->
          Mcmf.add_edge g ~from ~to_:node ~cap ~cost:0)
        in
        ignore (Mcmf.add_edge g ~from:node ~to_:sink_n ~cap ~cost:0 : Mcmf.edge);
        total_demand := !total_demand + cap;
        edges)
    in
    let required = List.sum (module Int) ss ~f:(fun s -> s.activation_generic) in
    ignore (payment input 1 : Mcmf.edge array);
    let fuel = payment output (required - 1) in
    let records = List.map ss ~f:(fun s ->
      let a = Mcmf.add_edge g ~from:src_n ~to_:bus.(output).(color_idx s.first) ~cap:1 ~cost:15 in
      let b = Mcmf.add_edge g ~from:src_n ~to_:bus.(output).(color_idx s.second) ~cap:1 ~cost:0 in
      s, a, b)
    in
    `Signets (records, fuel)
  in
  let add_filter ~input ~output f =
    let ca = color_idx f.color_a in
    let cb = color_idx f.color_b in
    let fin = Mcmf.add_node g in
    ability_inputs := ([ f.src.source_id ], (fun i -> i = ca || i = cb), fin) :: !ability_inputs;
    let pay c =
      ignore (Mcmf.add_edge g ~from:bus.(input).(c) ~to_:fin ~cap:1 ~cost:0 : Mcmf.edge)
    in
    if budget.as_any_color then (for i = 0 to 5 do pay i done)
    else (pay ca; if ca <> cb then pay cb);
    ignore (Mcmf.add_edge g ~from:fin ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
    total_demand := !total_demand + 1;
    let fout = Mcmf.add_node g in
    ignore (Mcmf.add_edge g ~from:src_n ~to_:fout ~cap:2 ~cost:20 : Mcmf.edge);
    let produce c = Mcmf.add_edge g ~from:fout ~to_:bus.(output).(c) ~cap:2 ~cost:0 in
    let a = produce ca in
    let b = if ca = cb then None else Some (produce cb) in
    `Filter (f, a, b)
  in
  let add_conversion ~input ~output id (convert : Mana_mode.conversion) =
    let fuel = Mcmf.add_node g in
    let cap = convert.activation_generic in
    ability_inputs := ([ id ], Fn.const true, fuel) :: !ability_inputs;
    Array.iter bus.(input) ~f:(fun from ->
      ignore (Mcmf.add_edge g ~from ~to_:fuel ~cap ~cost:0 : Mcmf.edge));
    ignore (Mcmf.add_edge g ~from:fuel ~to_:sink_n ~cap ~cost:0 : Mcmf.edge);
    total_demand := !total_demand + cap;
    let production, amount =
      match convert.output with
      | `One options -> Flexible options, 1
      | `All symbols -> Bundle { fixed = symbols; choice = [] }, List.length symbols
    in
    let from = Mcmf.add_node g in
    ignore (Mcmf.add_edge g ~from:src_n ~to_:from ~cap:amount ~cost:5 : Mcmf.edge);
    let edges = production_edges g ~from ~bus:bus.(output) production amount in
    `Conversion (id, production, amount, edges)
  in
  let transformers =
    List.mapi stages ~f:(fun i stage ->
      let input, output =
        match filter_mode with
        | Layered _ -> i, i + 1
        (* With filters, the unlayered relaxation only rejects infeasible
           subsets. Every accepted filter plan uses earlier inputs. *)
        | Unlayered -> (if List.is_empty active_filters then 0 else 1), 1
        | Signet_first_check ->
          (match stage with
           | Signets _ when List.is_empty budget.conversions -> 0, 1
           | Signets _ | Filter _ | Conversion _ -> 1, 1)
      in
      match stage with
      | Signets ss -> add_signets ~input ~output ss
      | Filter f -> add_filter ~input ~output f
      | Conversion (id, mode) -> add_conversion ~input ~output id mode)
  in
  (* Direct 0-cost sources (both single-mana AND multi-mana!) *)
  let improvise_set = Ids.Card_instance_id.Set.of_list improvise_artifacts in
  let convoke_map =
    Ids.Card_instance_id.Map.of_alist_reduce convoke_creatures ~f:(fun a _ -> a)
  in
  let handled_ids = ref Ids.Card_instance_id.Set.empty in
  let direct_records = ref [] in
  let improvise_edges = ref [] in
  let convoke_edges = ref [] in
  let add_convoke_edges ~from_node ~id =
    match Map.find convoke_map id with
    | None -> ()
    | Some cols ->
      let cnode = Mcmf.add_node g in
      let ce = Mcmf.add_edge g ~from:from_node ~to_:cnode ~cap:1 ~cost:4 in
      if generic_needed > 0
      then ignore (Mcmf.add_edge g ~from:cnode ~to_:generic_sink ~cap:1 ~cost:0 : Mcmf.edge);
      List.iter cols ~f:(fun col ->
        let ci = color_idx col in
        if req_counts.(ci) > 0
        then ignore (Mcmf.add_edge g ~from:cnode ~to_:spell_sym_sinks.(ci) ~cap:1 ~cost:0 : Mcmf.edge));
      List.iter hybrid_sinks ~f:(fun (colors, hnode) ->
        if List.exists colors ~f:(List.mem cols ~equal:Card.Color.equal)
        then ignore (Mcmf.add_edge g ~from:cnode ~to_:hnode ~cap:1 ~cost:0 : Mcmf.edge));
      List.iter phy_sinks ~f:(fun (pcol, pnode) ->
        if List.mem cols pcol ~equal:Card.Color.equal
        then ignore (Mcmf.add_edge g ~from:cnode ~to_:pnode ~cap:1 ~cost:0 : Mcmf.edge));
      convoke_edges := (id, ce) :: !convoke_edges
  in
  let unit_node () =
    let node = Mcmf.add_node g in
    ignore (Mcmf.add_edge g ~from:src_n ~to_:node ~cap:1 ~cost:0 : Mcmf.edge);
    node
  in
  (* CR 118.3, 702.51, 702.126. These are alternate uses of a single tap,
     even when an artifact creature qualifies for both. *)
  let add_tap_options ~from_node ~id ~penalty =
    if Set.mem improvise_set id && generic_needed > 0
    then (
      let e = Mcmf.add_edge g ~from:from_node ~to_:improvise_sink ~cap:1 ~cost:penalty in
      improvise_edges := (id, e) :: !improvise_edges);
    add_convoke_edges ~from_node ~id
  in
  (* CR 605.3a-c. Removing counters or activating Vivi does not use
     the permanent's tap. One edge counts the available mana, even for
     large counter totals. A reservation sets aside a whole activation. *)
  let add_nontapping src reserved =
    Option.iter (Mana_source.nontapping src) ~f:(fun (opts, amount, uses) ->
      if reserved > 0
      then (
        let node = Mcmf.add_node g in
        ignore (Mcmf.add_edge g ~from:src_n ~to_:node ~cap:reserved ~cost:0 : Mcmf.edge);
        List.iter opts ~f:(function
          | Colorless -> ()
          | Color col ->
            let ci = color_idx col in
            if lo_counts.(ci) > 0
            then ignore (Mcmf.add_edge g ~from:node ~to_:leave_open_sinks.(ci)
                           ~cap:reserved ~cost:0 : Mcmf.edge)));
      let cap = Int.min !total_demand ((uses - reserved) * amount) in
      if cap > 0
      then (
        let node = Mcmf.add_node g in
        let cost = 40 + if amount > 1 then 5 else 10 + (List.length opts * 3) in
        ignore (Mcmf.add_edge g ~from:src_n ~to_:node ~cap ~cost : Mcmf.edge);
        let output = Flexible opts in
        let edges = production_edges g ~from:node ~bus:bus.(0) output cap in
        let record = output, amount, 0, 0, false, Source_activation.No_tap, edges in
        direct_records := (src, [ record ]) :: !direct_records))
  in
  let add_direct src id dmodes =
      let multi = List.exists dmodes ~f:(fun (_, amount, _, _, _, _) -> amount > 1) in
      let snode = if multi then src_n else unit_node () in
      if not multi
      then
        List.iteri Card.Color.all ~f:(fun ci col ->
          if lo_counts.(ci) > 0 && can_reserve_color src col
          then ignore (Mcmf.add_edge g ~from:snode ~to_:leave_open_sinks.(ci) ~cap:1 ~cost:0 : Mcmf.edge));
      let mode_recs =
        List.filter_map dmodes ~f:(fun (options, amount, life_cost, self_damage, sacrifice_self, tap_cost) ->
          if forbid_one_life_sources && life_cost > 0
          then None
          else (
            let pen =
              (if multi then 5 else 10 + (List.length (symbols options) * 3))
              + (if requires_tap tap_cost then 0 else 40)
              + (if sacrifice_self then 1000 else 0)
              + life_penalty budget id ~amount life_cost self_damage
            in
            let mnode = Mcmf.add_node g in
            ignore (Mcmf.add_edge g ~from:snode ~to_:mnode ~cap:amount ~cost:pen : Mcmf.edge);
            let sym_edges =
              match options with
              | Spell_only _ | Cost_only _ ->
                production_edges g ~from:mnode ~bus:cost_bus options amount
              | Ability_only (symbols, allowed) ->
                List.concat_map !ability_inputs ~f:(fun (ids, accepts, to_) ->
                  if List.for_all ids ~f:(List.mem allowed ~equal:Ids.Card_instance_id.equal)
                  then List.filter_map symbols ~f:(fun sym ->
                    if accepts (sym_idx sym) then
                      Some (sym, Mcmf.add_edge g ~from:mnode ~to_ ~cap:1 ~cost:0)
                    else None)
                  else [])
              | Flexible _ | Bundle _ -> production_edges g ~from:mnode ~bus:bus.(0) options amount
            in
            Some (options, amount, life_cost, self_damage, sacrifice_self, tap_cost, sym_edges)))
      in
      if not (List.is_empty mode_recs)
      then direct_records := (src, mode_recs) :: !direct_records;
      if Set.mem improvise_set id || Map.mem convoke_map id
      then (
        (* An optional mode that consumes neither the tap nor the source
           also leaves the tap available for convoke. *)
        if not (List.is_empty dmodes)
           && List.for_all dmodes ~f:(fun (_, _, _, _, sac, tap) -> not (sac || requires_tap tap))
        then add_tap_options ~from_node:(unit_node ()) ~id ~penalty:5
        else if not multi then add_tap_options ~from_node:snode ~id ~penalty:5)
  in
  List.iter sources ~f:(fun src ->
    let id = src.source_id in
    if not (Set.mem !handled_ids id)
    then (
      handled_ids := Set.add !handled_ids id;
      let dmodes, reserved =
        Map.find mode_choices id |> Option.value_or_thunk ~default:(fun () -> direct_modes src, 0)
      in
      add_nontapping src reserved;
      if not (Set.mem active_tr_ids id) then add_direct src id dmodes));
  let add_nonmana id =
    if not (Set.mem !handled_ids id)
    then (
      handled_ids := Set.add !handled_ids id;
      add_tap_options ~from_node:(unit_node ()) ~id ~penalty:2)
  in
  List.iter improvise_artifacts ~f:add_nonmana;
  List.iter convoke_creatures ~f:(fun (id, _) -> add_nonmana id);
  (* Delve graveyard cards -> generic spell sink *)
  let delve_edge =
    if (not (List.is_empty delve_cards)) && generic_needed > 0
    then Some (Mcmf.add_edge g ~from:src_n ~to_:generic_sink ~cap:(List.length delve_cards) ~cost:1)
    else None
  in
  let demand = !total_demand in
  let flow, cost_score = Mcmf.run g ~src:src_n ~sink:sink_n ~max_flow:demand in
  if flow < demand
  then None
  else (
    let pool_spent =
      List.concat_map pool_edges ~f:(fun (sym, e) ->
        List.init (Mcmf.flow_used e) ~f:(fun _ -> sym))
    in
    let phy_life_paid =
      List.sum (module Int) !phy_life_edges ~f:(fun e -> Mcmf.flow_used e * 2)
    in
    let activations = ref [] in
    let leftover = ref [] in
    let restricted_leftover = ref [] in
    let life_paid = ref phy_life_paid in
    let self_dmg = ref 0 in
    let used_one_life_src = ref false in
    (* Reconstruct direct source activations (single + multi) *)
    List.iter (List.rev !direct_records) ~f:(fun (src, mode_recs) ->
      List.iter mode_recs ~f:(fun (options, amount, lc, sd, sac, tap, sym_edges) ->
        let used_syms =
          List.concat_map sym_edges ~f:(fun (sym, e) ->
            List.init (Mcmf.flow_used e) ~f:(fun _ -> sym))
        in
        (* Preserve one cost and one full output per activation. Only the
           final activation can leave extra mana in the pool. *)
        List.iter (List.chunks_of used_syms ~length:amount) ~f:(fun used_syms ->
          let extra = unused_mana options ~amount used_syms in
          if lc > 0 then used_one_life_src := true;
          life_paid := !life_paid + lc;
          self_dmg := !self_dmg + sd;
          (match options with
           | Spell_only (_, types) ->
             List.iter extra ~f:(fun symbol ->
               restricted_leftover := (symbol, types) :: !restricted_leftover)
           | _ -> leftover := extra @ !leftover);
          activations
          := ({ Source_activation.source_id = src.source_id
              ; produced = used_syms @ extra
              ; life_cost = lc
              ; self_damage = sd
              ; sacrifice_self = sac
              ; tap_cost = tap
              ; scry_on_spend = (match options with Cost_only (_, n) -> n | _ -> 0)
              }
              : Source_activation.t)
             :: !activations)));
    List.iter transformers ~f:(function
      | `Signets (records, inputs) ->
        List.iter (order_signets records inputs) ~f:(fun (s, e1, e2) ->
          if Mcmf.flow_used e1 = 0 then leftover := Mana_symbol.Color s.first :: !leftover;
          if Mcmf.flow_used e2 = 0 then leftover := Mana_symbol.Color s.second :: !leftover;
          activations
          := ({ Source_activation.source_id = s.src.source_id
              ; produced = [ Color s.first; Color s.second ]
              ; life_cost = 0
              ; self_damage = 0
              ; sacrifice_self = false
              ; tap_cost = own_tap_cost s.tap_self
              ; scry_on_spend = 0
              }
              : Source_activation.t)
             :: !activations)
      | `Filter (f, ea_out, eb_out_opt) ->
        let na = Mcmf.flow_used ea_out in
        let nb = Option.value_map eb_out_opt ~default:0 ~f:Mcmf.flow_used in
        let used =
          List.init na ~f:(fun _ -> Mana_symbol.Color f.color_a)
          @ List.init nb ~f:(fun _ -> Mana_symbol.Color f.color_b)
        in
        let unused_cnt = Int.max 0 (2 - na - nb) in
        let extra = List.init unused_cnt ~f:(fun _ -> Mana_symbol.Color f.color_a) in
        leftover := extra @ !leftover;
        activations
        := ({ Source_activation.source_id = f.src.source_id
            ; produced = used @ extra
            ; life_cost = 0
            ; self_damage = 0
            ; sacrifice_self = false
            ; tap_cost = own_tap_cost f.tap_self
            ; scry_on_spend = 0
            }
            : Source_activation.t)
           :: !activations
      | `Conversion (id, output, amount, edges) ->
        let used =
          List.filter_map edges ~f:(fun (sym, e) -> Option.some_if (Mcmf.flow_used e > 0) sym)
        in
        let extra = unused_mana output ~amount used in
        leftover := extra @ !leftover;
        activations :=
          { Source_activation.source_id = id
          ; produced = used @ extra
          ; life_cost = 0
          ; self_damage = 0
          ; sacrifice_self = false
          ; tap_cost = Tap_symbol
          ; scry_on_spend = 0
          } :: !activations);
    if not (within_budget budget ~paid:!life_paid ~activations:!activations)
    then None
    else (
      let delve_exile =
        match delve_edge with
        | None -> []
        | Some e -> List.take delve_cards (Mcmf.flow_used e)
      in
      let improvise_tap =
        List.filter_map !improvise_edges ~f:(fun (id, e) ->
          if Mcmf.flow_used e > 0 then Some id else None)
      in
      let convoke_tap =
        List.filter_map !convoke_edges ~f:(fun (id, e) ->
          if Mcmf.flow_used e > 0 then Some id else None)
      in
      let acts = List.rev !activations in
      let colors_spent, total_mana_spent = payment () in
      let plan : Payment_plan.t =
        { pool_spent
        ; activations = acts
        ; delve_exile
        ; improvise_tap
        ; convoke_tap
        ; life_paid = !life_paid
        ; self_damage_taken = !self_dmg
        ; colors_spent
        ; total_mana_spent
        ; leftover_to_pool = !leftover
        ; restricted_spent =
            List.filter_map restricted_edges ~f:(fun (mana, e) ->
              Option.some_if (Mcmf.flow_used e > 0) mana)
        ; restricted_leftover = !restricted_leftover
        }
      in
      Some (plan, cost_score, !used_one_life_src)))
;;

(** Solve each set of exclusive modes under the same life budget,
    preserving the flow network's source preferences across variants. *)
let solve_with_life_budget
  ~pool
  ~sources
  ~active_signets
  ~active_filters
  ~filter_mode
  ~cost
  ~generic_needed
  ~leave_open
  ~budget
  ~krrik_active
  ~delve_cards
  ~improvise_artifacts
  ~convoke_creatures
  =
  (* A spell-only source can't pay for a filter or Signet. A color not requested by this
     spell is interchangeable with any other for generic symbols. Keep otherwise-identical
     lands interchangeable for the search. *)
  let sources =
    (* Improvise and convoke can still use the source's tap through [unit_option] below.
       An unrelated artifact should not force a separate search branch for every land's
       printed one-mana mode. *)
    let pays_only_spell =
      (cost : Cr_mana_cost.t).colorless = 0
      && List.is_empty cost.colorless_hybrid
      && List.is_empty leave_open
      && List.is_empty active_signets
      && List.is_empty active_filters
      && List.is_empty budget.conversions
    in
    let colors =
      lazy
        (cost.colored
         @ cost.phyrexian
         @ cost.colorless_hybrid
         @ List.concat_map cost.hybrid ~f:(fun (a, b) -> [ a; b ]))
    in
    List.map sources ~f:(fun (src : Mana_source.t) ->
      match
        List.find_map src.modes ~f:(function
          | Conditional { options; spend = `Spell (n, types); _ } when n > 1 ->
            Some (options, n, types)
          | _ -> None)
      with
      | None -> src
      | Some (options, n, types) ->
        let covers_one_mana =
          pays_only_spell
          && List.for_all Card.Color.all ~f:(fun c ->
            List.mem options (Mana_symbol.Color c) ~equal:Mana_symbol.equal)
        in
        let requested =
          List.filter options ~f:(function
            | Mana_symbol.Color c -> List.mem (force colors) c ~equal:Card.Color.equal
            | Colorless -> cost.colorless > 0 || not (List.is_empty cost.colorless_hybrid))
        in
        let options =
          if budget.as_any_color || List.is_empty requested
          then List.take options 1
          else requested
        in
        let modes =
          List.filter src.modes ~f:(function
            | Conditional { spend = `Spell (m, ts); _ }
              when n = m && List.equal Card.Card_type.equal types ts -> false
            | Produce_choice { amount = 1; self_damage = 0; tap_self = true; _ }
              when covers_one_mana -> false
            | _ -> true)
        in
        { src with
          modes =
            Conditional { options; spend = `Spell (n, types); abilities = [] } :: modes
        })
  in
  (* CR 118.3, 605.3. A tap can either generate a whole multi-mana output
     or be used once for one of the unit options (including leave_open).
     A capacity of two on a shared edge would still allow mixing CC with U. *)
  let alternatives =
    List.filter_map sources ~f:(fun (src : Mana_source.t) ->
      let modes = direct_modes src in
      let multi, single = List.partition_tf modes ~f:(fun (_, n, _, _, _, _) -> n > 1) in
      let max_reserved =
        match leave_open, Mana_source.nontapping src with
        | [], _ | _, None -> 0
        | _, Some (options, _, uses) ->
          Int.min uses (List.count leave_open ~f:(fun col ->
            List.mem options (Mana_symbol.Color col) ~equal:Mana_symbol.equal))
      in
      if List.is_empty multi && max_reserved = 0 then None
      else (
        let id = src.source_id in
        let improvise =
          generic_needed > 0 && List.mem improvise_artifacts id ~equal:Ids.Card_instance_id.equal
        in
        let convoke = List.Assoc.find convoke_creatures id ~equal:Ids.Card_instance_id.equal in
        let unit_option =
          not (List.is_empty single)
          || List.exists leave_open ~f:(can_reserve_color src)
          || ((improvise || Option.is_some convoke)
              && List.exists multi ~f:(fun (_, _, _, _, sac, tap) -> sac || requires_tap tap))
        in
        if (not unit_option) && List.length multi = 1 && max_reserved = 0 then None
        else (
          let losses =
            List.map modes ~f:(fun (_, _, _, damage, _, _) ->
              if damage > 0 then budget.damage_loss id damage else 0)
          in
          let key =
            [%sexp
              (src.modes : Mana_mode.t list),
              (losses : int list),
              (improvise : bool),
              (convoke : Card.Color.t list option)]
          in
          let tap_choices =
            List.map multi ~f:List.return @ if unit_option || List.is_empty multi then [ single ] else []
          in
          let choices = List.concat_map tap_choices ~f:(fun modes ->
            List.init (max_reserved + 1) ~f:(fun reserved -> modes, reserved))
          in
          Some (key, id, choices))))
    |> List.stable_sort ~compare:(fun (a, _, _) (b, _, _) -> Sexp.compare a b)
  in
  let life_symbols = life_symbol_count cost ~krrik_active in
  let try_variant mode_choices =
    let max_phy = Int.min life_symbols (budget.available / 2) in
    match
      solve_network
        ~pool
        ~sources
        ~active_signets
        ~active_filters
        ~filter_mode
        ~cost
        ~generic_needed
        ~leave_open
        ~budget
        ~max_phy_life_pips:max_phy
        ~forbid_one_life_sources:false
        ~krrik_active
        ~delve_cards
        ~improvise_artifacts
        ~convoke_creatures
        ~mode_choices
    with
    | Some (plan, score, _) -> Some (plan, score)
    | None ->
      if life_symbols = 0
      then None
      else (
        (* If a 1-life mana source combined with Phyrexian life exceeded the budget,
           try forbidding 1-life sources first, then stepping down Phyrexian life cap. *)
        match
          solve_network
            ~pool
            ~sources
            ~active_signets
            ~active_filters
            ~filter_mode
            ~cost
            ~generic_needed
            ~leave_open
            ~budget
            ~max_phy_life_pips:max_phy
            ~forbid_one_life_sources:true
            ~krrik_active
            ~delve_cards
            ~improvise_artifacts
            ~convoke_creatures
            ~mode_choices
        with
        | Some (plan, score, _) -> Some (plan, score)
        | None ->
          let rec step cap =
            if cap < 0
            then None
            else (
              match
                solve_network
                  ~pool
                  ~sources
                  ~active_signets
                  ~active_filters
                  ~filter_mode
                  ~cost
                  ~generic_needed
                  ~leave_open
                  ~budget
                  ~max_phy_life_pips:cap
                  ~forbid_one_life_sources:false
                  ~krrik_active
                  ~delve_cards
                  ~improvise_artifacts
                  ~convoke_creatures
                  ~mode_choices
              with
              | Some (plan, score, _) -> Some (plan, score)
              | None -> step (cap - 1))
          in
          step (Int.min (max_phy - 1) 4))
  in
  (* Interchangeable copies use nondecreasing option indices. N copies
     of Sol Ring with Urza therefore need only N+1 assignments. *)
  let best = ref None in
  let rec search choices previous remaining = function
    | [] ->
      Option.iter (try_variant choices) ~f:(fun (plan, score) ->
        match !best with
        | Some (_, old) when old <= score -> ()
        | _ -> best := Some (plan, score))
    | (key, id, variants) :: rest ->
      let start = match previous with
        | Some (prev, i) when Sexp.equal prev key -> i
        | _ -> 0
      in
      List.iteri variants ~f:(fun i ((_, reserved) as variant) ->
        if i >= start && reserved <= remaining
        then search (Map.set choices ~key:id ~data:variant) (Some (key, i))
               (remaining - reserved) rest)
  in
  search Ids.Card_instance_id.Map.empty None (List.length leave_open) alternatives;
  Option.map !best ~f:fst
;;

let filter_pair_key (f : filter_info) =
  let a = color_idx f.color_a in
  let b = color_idx f.color_b in
  sprintf "%d:%d" (Int.min a b) (Int.max a b)
;;

let initial_filter_colors ~budget ~pool ~sources ~signets =
  let wave0_has_any = ref (Mana_pool.total pool > 0) in
  let reached = Array.create ~len:5 false in
  List.iter Card.Color.all ~f:(fun col ->
    if Mana_pool.get pool (Color col) > 0 then reached.(color_idx col) <- true);
  let reach opts =
    wave0_has_any := true;
    List.iter opts ~f:(function
      | Mana_symbol.Color c -> reached.(color_idx c) <- true
      | Colorless -> ())
  in
  List.iter sources ~f:(fun src ->
    Option.iter (Mana_source.nontapping src) ~f:(fun (opts, _, _) -> reach opts);
    List.iter (direct_modes src) ~f:(fun (opts, _, _, _, _, _) -> reach (symbols opts)));
  if !wave0_has_any
  then (
    if budget.as_any_color then Array.fill reached ~pos:0 ~len:5 true;
    List.iter budget.conversions ~f:(fun (_, converter) ->
      match converter.output with `All syms | `One syms -> reach syms);
    List.iter signets ~f:(fun s ->
      reached.(color_idx s.first) <- true;
      reached.(color_idx s.second) <- true));
  reached
;;

(* CR 605.3. A filter needs an earlier input. Reachability can rule out
   a prefix, but only the layered network checks the actual quantities.
   Try the existing order first. Budget 5! complete or dead-end orders,
   enough for a five-color cycle, without building a factorial-size list. *)
let find_filter_order ~initial filters ~f =
  let trials = ref 120 in
  let rec search reached rev xs =
    let seen = Hash_set.create (module String) in
    let ready = List.filter_mapi xs ~f:(fun i x ->
      let key = filter_pair_key x in
      if Hash_set.mem seen key || not (reached.(color_idx x.color_a) || reached.(color_idx x.color_b))
      then None
      else (
        Hash_set.add seen key;
        Some (i, x)))
    in
    match ready with
    | [] ->
      Int.decr trials;
      if List.is_empty xs then f (List.rev rev) else None
    | _ ->
      List.find_map ready ~f:(fun (i, x) ->
        if !trials = 0 then None
        else (
          let next = Array.copy reached in
          next.(color_idx x.color_a) <- true;
          next.(color_idx x.color_b) <- true;
          search next (x :: rev) (List.filteri xs ~f:(fun j _ -> j <> i))))
  in
  search initial [] filters
;;

let reachable_filters ~budget ~pool ~sources ~signets ~filters =
  let reached = initial_filter_colors ~budget ~pool ~sources ~signets in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter filters ~f:(fun f ->
      let ca = color_idx f.color_a in
      let cb = color_idx f.color_b in
      if reached.(ca) || reached.(cb)
      then (
        if not reached.(ca)
        then (
          reached.(ca) <- true;
          changed := true);
        if not reached.(cb)
        then (
          reached.(cb) <- true;
          changed := true)))
  done;
  List.filter filters ~f:(fun f -> reached.(color_idx f.color_a) || reached.(color_idx f.color_b))
;;

(** Enumerate subsets of [xs] of exact size [k], deduplicating structurally identical elements
    (e.g. multiple copies of the same Filter pair) so we never repeat symmetric subsets. *)
let rec choose_k_distinct ~key k xs =
  if k = 0
  then [ [] ]
  else (
    match xs with
    | [] -> []
    | _ ->
      let seen = Hash_set.create (module String) in
      let rec loop acc = function
        | [] -> List.rev acc
        | x :: tl ->
          let kx = key x in
          if Hash_set.mem seen kx
          then loop acc tl
          else (
            Hash_set.add seen kx;
            let with_x = List.map (choose_k_distinct ~key (k - 1) tl) ~f:(fun s -> x :: s) in
            loop (List.rev_append with_x acc) tl)
      in
      loop [] xs)
;;

(** Quick O(N) necessary upper bound: total available mana + delve + improvise + convoke +
    Phyrexian life pips must cover total spell demand + leave_open. *)
let quick_mana_upper_bound
  ~restricted
  ~conversion_mana
  ~pool
  ~sources
  ~(active_signets : signet_info list)
  ~(active_filters : filter_info list)
  ~cost
  ~generic_needed
  ~leave_open
  ~life_available
  ~krrik_active
  ~delve_cards
  ~improvise_artifacts
  ~convoke_creatures
  =
  let active_tr_ids =
    List.map active_signets ~f:(fun s -> s.src.source_id)
    @ List.map active_filters ~f:(fun f -> f.src.source_id)
    |> Ids.Card_instance_id.Set.of_list
  in
  let direct_cap =
    restricted
    + Mana_pool.total pool
    + List.sum (module Int) sources ~f:(fun (src : Mana_source.t) ->
        Mana_source.nontapping_output src
        + if Set.mem active_tr_ids src.source_id
        then 0
        else
          List.fold (direct_modes src) ~init:0 ~f:(fun acc (_, amt, _, _, _, _) -> Int.max acc amt))
  in
  let tr_net =
    List.sum (module Int) active_signets ~f:(fun s -> 2 - s.activation_generic)
    + List.length active_filters + conversion_mana
  in
  let extra_nonmana =
    List.length delve_cards + List.length improvise_artifacts + List.length convoke_creatures
  in
  let phy_count = life_symbol_count cost ~krrik_active in
  let max_phy_life = Int.min phy_count (life_available / 2) in
  let total_need =
    List.length cost.colored
    + cost.colorless
    + List.length cost.hybrid
    + List.length cost.colorless_hybrid
    + List.length cost.phyrexian
    + generic_needed
    + List.length leave_open
  in
  (* No collection of transformers can supply its own initial mana. *)
  (Set.is_empty active_tr_ids || direct_cap > 0)
  && direct_cap + tr_net + extra_nonmana + max_phy_life >= total_need
;;

(** Drop unneeded Signets from a feasible activation set. *)
let prune_signets ~try_signets initial_plan signets =
  if List.length signets <= 1
  then initial_plan
  else (
    let rec drop cur_plan kept = function
      | [] -> cur_plan
      | s :: rest ->
        let without_s = List.rev_append kept rest in
        if List.is_empty without_s
        then cur_plan
        else (
          match try_signets without_s with
          | Some p -> drop p kept rest
          | None -> drop cur_plan (s :: kept) rest)
    in
    drop initial_plan [] signets)
;;

(* CR 605.3. Conversions can consume a filter's output or supply its input. Keep each
   payment in a strictly earlier layer than its production. Try existing stages first and
   avoid permuting identical conversions. *)
let find_conversion_order ~stages ~conversions ~f =
  let rec search rev stages = function
    | [] -> f (Layered (List.rev_append rev stages))
    | conversions ->
      let next_stage =
        match stages with
        | [] -> None
        | stage :: rest -> search (stage :: rev) rest conversions
      in
      (match next_stage with
       | Some _ -> next_stage
       | None ->
         List.find_mapi conversions ~f:(fun i (id, mode) ->
           if List.exists (List.take conversions i) ~f:(fun (_, other) ->
                Mana_mode.equal_conversion other mode)
           then None
           else (
             let rest = List.filteri conversions ~f:(fun j _ -> i <> j) in
             search (Conversion (id, mode) :: rev) stages rest)))
  in
  search [] stages conversions
;;

let find_with_signets ~signets
  ~pool ~sources ~(cost : Cr_mana_cost.t) ~x ~leave_open ~budget ~krrik_active
  ~delve_cards ~improvise_artifacts ~convoke_creatures
  =
  let life_available = budget.available in
  let generic_needed = cost.generic + (cost.x_count * Int.max 0 x) in
  let filters = extract_filters sources in
  let run_one ~active_signets ~active_filters ~filter_mode =
    if not
         (quick_mana_upper_bound
            ~restricted:(List.length budget.restricted_pool)
            ~conversion_mana:(List.sum (module Int) budget.conversions ~f:(fun (_, c) ->
              (match c.output with `One _ -> 1 | `All xs -> List.length xs) - c.activation_generic))
            ~pool
            ~sources
            ~active_signets
            ~active_filters
            ~cost
            ~generic_needed
            ~leave_open
            ~life_available
            ~krrik_active
            ~delve_cards
            ~improvise_artifacts
            ~convoke_creatures)
    then None
    else (
      let solve filter_mode =
        solve_with_life_budget
          ~pool
          ~sources
          ~active_signets
          ~active_filters
          ~filter_mode
          ~cost
          ~generic_needed
          ~leave_open
          ~budget
          ~krrik_active
          ~delve_cards
          ~improvise_artifacts
          ~convoke_creatures
      in
      match budget.conversions, filter_mode with
      | [], _ -> solve filter_mode
      | conversions, Layered stages -> find_conversion_order ~stages ~conversions ~f:solve
      | conversions, Unlayered when List.is_empty active_filters ->
        find_conversion_order ~stages:(signet_group active_signets) ~conversions ~f:solve
      (* Filter subsets use a relaxed graph only to rule out infeasible sets. *)
      | _, (Signet_first_check | Unlayered) -> solve filter_mode)
  in
  (* Step 1: Fast path — 0 Signets, 0 Filter-mode activations (all filters still work as {T}: Add {C}) *)
  match run_one ~active_signets:[] ~active_filters:[] ~filter_mode:Unlayered with
  | Some _ as ok -> ok
  | None ->
    (* Try the chosen Signets before adding filter activations. *)
    let step2 =
      if List.is_empty signets
      then None
      else (
        match run_one ~active_signets:signets ~active_filters:[] ~filter_mode:Unlayered with
        | None -> None
        | Some plan ->
          Some
            (prune_signets
               ~try_signets:(fun sigs ->
                 run_one ~active_signets:sigs ~active_filters:[] ~filter_mode:Unlayered)
               plan
               signets))
    in
    (match step2 with
     | Some _ as ok -> ok
     | None ->
       (* Try increasing filter subsets, placing the Signets before,
          after, or between the chosen filters. *)
       let solve_filter_subset ~split ~active_signets flts =
         (* A leading Signet only helps when a filter can use its output.
            Other Signets can stay in their original group. *)
         let leads =
           if not split then []
           else (
             let compare a b =
               [%compare: Card.Color.t * Card.Color.t] (a.first, a.second) (b.first, b.second)
             in
             List.stable_dedup active_signets ~compare
             |> List.filter ~f:(fun s ->
               List.exists flts ~f:(fun f ->
                 let accepts c = Card.Color.equal c f.color_a || Card.Color.equal c f.color_b in
                 accepts s.first || accepts s.second)))
         in
         let unlayered_ok =
           if split && List.is_empty leads then false
           else if List.length flts <= 1 && List.length leads <= 1 then true
           else
             let filter_mode = if split then Signet_first_check else Unlayered in
             Option.is_some (run_one ~active_signets ~active_filters:flts ~filter_mode)
         in
         if not unlayered_ok
         then None
         else (
           let n = List.length flts in
           let initial = initial_filter_colors ~budget ~pool ~sources ~signets:active_signets in
           let try_groups leading remaining positions =
             List.find_map positions ~f:(fun before ->
               let try_orders ss =
                 find_filter_order ~initial flts ~f:(fun ord ->
                   let stages =
                     signet_group leading @ filter_stages (List.take ord before)
                     @ signet_group ss @ filter_stages (List.drop ord before)
                   in
                   run_one ~active_signets:(leading @ ss) ~active_filters:ord
                     ~filter_mode:(Layered stages))
               in
               Option.map (try_orders remaining) ~f:(fun plan ->
                 prune_signets ~try_signets:try_orders plan remaining))
           in
           if not split then (
             let positions = if List.is_empty active_signets then [ 0 ] else 0 :: n :: List.range 1 n in
             try_groups [] active_signets positions)
           else (
             (* At most one lead per distinct output pair, with no
                permutations of the remaining Signets. *)
             List.find_map leads ~f:(fun first ->
               let rest = List.filter active_signets ~f:(fun s ->
                 not (Ids.Card_instance_id.equal s.src.source_id first.src.source_id))
               in
               try_groups [ first ] rest (List.range 1 (n + 1)))))
       in
       if List.is_empty filters
       then None
       else (
         let reach_no_sig =
           reachable_filters ~budget ~pool ~sources ~signets:[] ~filters
         in
         let reach_with_sig =
           if List.is_empty signets
           then []
           else (
             (* CR 118.10. Remove occupied taps before deduplicating
                equivalent filters, so a second free copy stays eligible. *)
             let occupied =
               List.map signets ~f:(fun s -> s.src.source_id) |> Ids.Card_instance_id.Set.of_list
             in
             let filters = List.filter filters ~f:(fun f -> not (Set.mem occupied f.src.source_id)) in
             reachable_filters ~budget ~pool ~sources ~signets ~filters)
         in
         let max_k = Int.max (List.length reach_no_sig) (List.length reach_with_sig) in
         let rec try_size ~split k =
           if k > max_k
           then None
           else (
             let from_no_sig =
               if not split && k <= List.length reach_no_sig
               then
                 List.find_map
                   (choose_k_distinct ~key:filter_pair_key k reach_no_sig)
                   ~f:(solve_filter_subset ~split ~active_signets:[])
               else None
             in
             match from_no_sig with
             | Some _ as ok -> ok
             | None ->
               let from_with_sig =
                 if (not (List.is_empty signets)) && k <= List.length reach_with_sig
                 then
                   List.find_map
                     (choose_k_distinct ~key:filter_pair_key k reach_with_sig)
                     ~f:(solve_filter_subset ~split ~active_signets:signets)
                 else None
               in
               (match from_with_sig with
                | Some _ as ok -> ok
                | None -> try_size ~split (k + 1)))
         in
         match try_size ~split:false 1 with
         | None when List.length signets >= 2 -> try_size ~split:true 1
         | result -> result))
;;

let find_direct_payment
  ~pool ~sources ~cost ~x ~leave_open ~budget ~krrik_active
  ~delve_cards ~improvise_artifacts ~convoke_creatures
  =
  let signets = extract_signets sources in
  let solve signets =
    find_with_signets ~signets ~pool ~sources ~cost ~x ~leave_open ~budget ~krrik_active
      ~delve_cards ~improvise_artifacts ~convoke_creatures
  in
  match solve signets with
  | Some _ as plan -> plan
  | None ->
    (* CR 605.3. Urza can tap one Signet for the mana that starts another.
       Keeping every Signet active removes every such direct tap from the
       graph. Only retry Signets that have a competing use for that tap. *)
    let optional =
      List.filter_map signets ~f:(fun (s : signet_info) ->
        let id = s.src.source_id in
        let convoke = List.Assoc.find convoke_creatures id ~equal:Ids.Card_instance_id.equal in
        let improvise = List.mem improvise_artifacts id ~equal:Ids.Card_instance_id.equal in
        if List.is_empty (direct_modes s.src) && Option.is_none convoke && not improvise
        then None
        else (
          let key =
            Sexp.to_string
              [%sexp
                (s.src.modes : Mana_mode.t list),
                (improvise : bool),
                (convoke : Card.Color.t list option)]
          in
          Some (key, id)))
      |> List.stable_sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    in
    (* Group equal modes before choosing. Interleaved copies then yield
       one subset for each count, independent of their battlefield order.
       The all-direct and all-Signet cases were already tried above. *)
    let stop = Int.min (List.length signets) (List.length optional + 1) in
    List.find_map (List.range 1 stop) ~f:(fun n ->
      List.find_map (choose_k_distinct ~key:fst n optional) ~f:(fun direct ->
        let ids = Ids.Card_instance_id.Set.of_list (List.map direct ~f:snd) in
        solve (List.filter signets ~f:(fun s -> not (Set.mem ids s.src.source_id)))))
;;

(* Prefer direct payments. When a color conversion is necessary, reserve its tap first and
   add both the activation demand and its actual outputs to the network. Sources with the
   same modes are interchangeable. *)
let find_payment
  ~pool
  ~sources
  ~cost
  ~x
  ~leave_open
  ~budget
  ~krrik_active
  ~delve_cards
  ~improvise_artifacts
  ~convoke_creatures
  =
  let solve conversions =
    let ids = Ids.Card_instance_id.Set.of_list (List.map conversions ~f:fst) in
    let remaining id = not (Set.mem ids id) in
    let sources =
      List.filter (sources : Mana_source.t list) ~f:(fun src -> remaining src.source_id)
    in
    let attempt = { budget with conversions } in
    let result =
      find_direct_payment
        ~pool
        ~sources
        ~cost
        ~x
        ~leave_open
        ~budget:attempt
        ~krrik_active
        ~delve_cards
        ~improvise_artifacts:(List.filter improvise_artifacts ~f:remaining)
        ~convoke_creatures:
          (List.filter convoke_creatures ~f:(fun (id, _) -> remaining id))
    in
    if attempt.insufficient_life then budget.insufficient_life <- true;
    result
  in
  match
    find_direct_payment
      ~pool
      ~sources
      ~cost
      ~x
      ~leave_open
      ~budget
      ~krrik_active
      ~delve_cards
      ~improvise_artifacts
      ~convoke_creatures
  with
  | Some _ as plan -> plan
  | None ->
    let choices =
      List.filter_map sources ~f:(fun src ->
        let modes =
          List.filter_map src.modes ~f:(function
            | Convert c -> Some c
            | _ -> None)
        in
        if List.is_empty modes
        then None
        else
          Some
            ( Sexp.to_string ([%sexp_of: Mana_mode.t list] src.modes)
            , (src.source_id, modes) ))
    in
    let rec try_modes selected = function
      | [] -> solve (List.rev selected)
      | (_, (id, modes)) :: rest ->
        List.find_map modes ~f:(fun mode -> try_modes ((id, mode) :: selected) rest)
    in
    List.find_map
      (List.range 1 (List.length choices + 1))
      ~f:(fun k ->
        List.find_map (choose_k_distinct ~key:fst k choices) ~f:(fun subset ->
          try_modes [] subset))
;;

(* The network prices mana units, but a Tomb deals two damage even
   when spending just one. On a life shortfall, try without costly
   multi-mana activations, then admit distinct sets of them. Damage
   and life costs also apply to bundled production. *)
let retry_multi_mana_sources sources budget ~find =
  let costly (src : Mana_source.t) mode =
    let costs_life life_cost damage =
      life_cost > 0 || (damage > 0 && budget.damage_loss src.source_id damage > 0)
    in
    match mode with
    | Mana_mode.Produce_choice { amount; life_cost; self_damage; _ } ->
      amount > 1 && costs_life life_cost self_damage
    | Produce_bundle { symbols; choice; life_cost; self_damage; _ } ->
      Mana_mode.bundle_size symbols choice > 1
      && costs_life life_cost self_damage
    | _ -> false
  in
  let candidates = List.filter sources ~f:(fun (src : Mana_source.t) -> List.exists src.modes ~f:(costly src)) in
  let key (src : Mana_source.t) = Sexp.to_string ([%sexp (src.modes : Mana_mode.t list)]) in
  let try_subset subset =
    let allowed = Ids.Card_instance_id.Set.of_list (List.map subset ~f:(fun (s : Mana_source.t) -> s.source_id)) in
    find (List.map sources ~f:(fun (src : Mana_source.t) ->
      if Set.mem allowed src.source_id then src
      else { src with modes = List.filter src.modes ~f:(Fn.non (costly src)) }))
  in
  List.find_map (List.range 0 (List.length candidates + 1)) ~f:(fun n ->
    List.find_map (choose_k_distinct ~key n candidates) ~f:try_subset)
;;

let solve_payment
  ~pool
  ~sources
  ~(cost : Cr_mana_cost.t)
  ?(restricted_pool = [])
  ?(x = 0)
  ?(leave_open = [])
  ?(life_available = 40)
  ?(life_due = 0)
  ?improvise_bound
  ?(damage_loss = fun _ amount -> amount)
  ?(as_any_color = false)
  ?(krrik_active = false)
  ?(delve_cards = [])
  ?(improvise_artifacts = [])
  ?(convoke_creatures = [])
  ()
  =
  let available = life_available - life_due + max_mana_life_gain ~damage_loss sources in
  let budget =
    { available; restricted_pool; initial = life_available; due_after_mana = life_due; damage_loss
    ; priority = Normal; improvise_bound; as_any_color; conversions = []; insufficient_life = false }
  in
  let find ?(sources = sources) budget =
    find_payment ~pool ~sources ~cost ~x ~leave_open ~budget ~krrik_active
      ~delve_cards ~improvise_artifacts ~convoke_creatures
  in
  let invalid_bound =
    match improvise_bound with
    | None -> false
    | Some (`At_most n) -> n < 0
    | Some (`At_least n) -> n < 0 || n > cost.generic + (cost.x_count * Int.max 0 x)
  in
  if available < 0 || invalid_bound then None
  else (
    let result =
      match find budget with
      | None when budget.insufficient_life ->
        (* Without a final payment, damage alone cannot make a plan
           illegal. First try spending mana for every Phyrexian symbol. *)
        let without_final_payment =
          if life_due = 0 then find { budget with priority = Minimize_payments }
          else None
        in
        (match without_final_payment with
         | Some _ as plan -> plan
         | None ->
           retry_multi_mana_sources sources budget ~find:(fun sources ->
             find ~sources { budget with priority = Minimize_loss }))
      | result -> result
    in
    Option.map result ~f:(fun plan ->
      if plan.life_paid = 0 || plan.life_paid + plan.self_damage_taken + life_due <= life_available
      then plan
      else (
        let gains, rest =
          List.partition_tf plan.activations ~f:(fun a -> activation_loss ~damage_loss a < 0)
        in
        let payments, rest = List.partition_tf rest ~f:(fun a -> a.life_cost > 0) in
        { plan with activations = gains @ payments @ rest })))
;;

let total_available_mana ~pool ~(sources : Mana_source.t list) =
  let base_mana =
    Mana_pool.total pool
    + List.sum (module Int) sources ~f:(fun (s : Mana_source.t) ->
        Mana_source.nontapping_output s
        + List.fold s.modes ~init:0 ~f:(fun acc -> function
          | Produce_choice { amount; _ } -> Int.max acc amount
          | Convert { activation_generic; output } ->
            Int.max acc ((match output with `One _ -> 1 | `All xs -> List.length xs) - activation_generic)
          | Produce_bundle { symbols; choice; _ } -> Int.max acc (Mana_mode.bundle_size symbols choice)
          | Produce_pair { activation_generic = 0; _ } -> Int.max acc 2
          | Conditional { spend = `Spell (amount, _); _ } -> Int.max acc amount
          | Conditional _ | Tap_without_symbol _ -> Int.max acc 1
          | _ -> acc))
  in
  let signet_bonus =
    if base_mana <= 0
    then 0
    else
      (* CR 118.10. A Signet nets one mana. If the same tap can produce
         mana directly (Urza, Urborg), base_mana already counts at least
         that much. Independent nontapping abilities can still seed it. *)
      List.count sources ~f:(fun (s : Mana_source.t) ->
        List.exists s.modes ~f:(function
          | Produce_pair { activation_generic; _ } -> activation_generic = 1
          | _ -> false)
        && List.is_empty (direct_modes s))
  in
  base_mana + signet_bonus
;;

(** Maximum affordable X after cost reductions and payments. *)
let max_affordable_x
  ~pool
  ~sources
  ~(cost : Cr_mana_cost.t)
  ?(restricted_pool = [])
  ?(reduction = 0)
  ?(life_available = 40)
  ?(life_due = 0)
  ?(damage_loss = fun _ amount -> amount)
  ?(as_any_color = false)
  ?(krrik_active = false)
  ?(delve_cards = [])
  ?(improvise_artifacts = [])
  ?(convoke_creatures = [])
  ()
  =
  if cost.x_count <= 0
  then 0
  else (
    let upper =
      Int.max
        0
        ((total_available_mana ~pool ~sources
          + List.length restricted_pool
          + reduction
          + List.length delve_cards
          + List.length improvise_artifacts
          + List.length convoke_creatures
          + life_symbol_count cost ~krrik_active)
         / cost.x_count)
    in
    let can_pay ~life_available ~damage_loss x =
      Option.is_some
        (solve_payment
           ~pool ~sources ~restricted_pool ~cost:(Cr_mana_cost.payable cost ~x ~reduction)
           ~life_available ~life_due ~damage_loss ~as_any_color ~krrik_active
           ~delve_cards ~improvise_artifacts ~convoke_creatures ())
    in
    let rec maximum feasible lo hi =
      if lo >= hi then lo
      else (
        let mid = hi - ((hi - lo) / 2) in
        if feasible mid then maximum feasible mid hi else maximum feasible lo (mid - 1))
    in
    let actual = can_pay ~life_available ~damage_loss in
    let gain = max_mana_life_gain ~damage_loss sources in
    if gain = 0 then maximum actual 0 upper
    else (
      (* CR 601.2g–h. A larger X can fund a life payment by using another
         mana ability. Binary search only the optimistic bound, granting all
         possible life gains up front and ignoring damage. Then check the
         actual activations from the top down, as for the X prompt. *)
      let optimistic = can_pay ~life_available:(life_available + gain) ~damage_loss:(fun _ _ -> 0) in
      let rec descend x = if x = 0 || actual x then x else descend (x - 1) in
      descend (maximum optimistic 0 upper)))
;;

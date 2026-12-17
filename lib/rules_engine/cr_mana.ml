open! Core
open Quadrille_protocol
open Cr_types

module Mana_mode = struct
  type t =
    | Produce_choice of
        { options : Mana_symbol.t list
        ; amount : int
        ; life_cost : int
        ; self_damage : int
        ; sacrifice_self : bool
        ; tap_self : bool
        }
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
  [@@deriving sexp, compare, equal]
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

  let max_mana_output t =
    List.fold t.modes ~init:0 ~f:(fun acc -> function
      | Produce_choice { amount; _ } -> Int.max acc amount
      | Produce_pair { activation_generic; _ } -> Int.max acc (2 - activation_generic)
      | Filter_pair _ -> Int.max acc 1)
  ;;
end

module Source_activation = struct
  type t =
    { source_id : Ids.Card_instance_id.t
    ; produced : Mana_symbol.t list
    ; life_cost : int
    ; self_damage : int
    ; sacrifice_self : bool
    ; tap_self : bool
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
    }
  [@@deriving sexp, compare, equal]
end

(* CR 119.4, 601.2g-h and 605.3b. Damaging mana abilities may be
   lethal, but the spell or ability's subsequent life costs must still
   be payable. Life-only mana activations can happen before damage. *)
type payment_priority = Normal | Minimize_payments | Minimize_loss

type life_budget =
  { available : int
  ; due_after_mana : int
  ; initial : int
  ; damage_loss : Ids.Card_instance_id.t -> int -> int
  ; priority : payment_priority
  ; mutable insufficient_life : bool
  }

let activation_loss ~damage_loss (a : Source_activation.t) =
  if a.self_damage = 0 then 0 else damage_loss a.source_id a.self_damage
;;

(* Optimistic bound for the flow network only. Verify actual activations below. *)
let max_mana_life_gain ~damage_loss sources =
  List.sum (module Int) sources ~f:(fun (src : Mana_source.t) ->
    List.fold src.modes ~init:0 ~f:(fun gain -> function
      | Produce_choice { self_damage; _ } when self_damage > 0 ->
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
    | Produce_pair _ | Filter_pair _ -> false)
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

type filter_order_mode =
  | Unlayered
  | Layered of filter_info list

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
  | Pair of Mana_symbol.t * Mana_symbol.t

let symbols = function
  | Flexible choices -> choices
  | Pair (a, b) -> [ a; b ]
;;

let production_edges g ~from ~bus output amount =
  let cap = match output with Pair _ -> 1 | Flexible _ -> amount in
  List.map (symbols output) ~f:(fun sym ->
    sym, Mcmf.add_edge g ~from ~to_:bus.(sym_idx sym) ~cap ~cost:0)
;;

let unused_mana output ~amount used =
  match output, used with
  | Pair (a, b), [ sym ] -> [ if Mana_symbol.equal sym a then b else a ]
  | Pair _, _ -> []
  | Flexible choices, _ ->
    List.init (Int.max 0 (amount - List.length used)) ~f:(fun _ -> List.hd_exn choices)
;;

let direct_modes (src : Mana_source.t) =
  List.filter_map src.modes ~f:(function
    | Produce_choice { options; amount; life_cost; self_damage; sacrifice_self; tap_self }
      when amount > 0 && not (List.is_empty options) ->
      Some (Flexible options, amount, life_cost, self_damage, sacrifice_self, tap_self)
    | Produce_pair { first; second; activation_generic = 0; tap_self } ->
      Some (Pair (Color first, Color second), 2, 0, 0, false, tap_self)
    | _ -> None)
;;

(** Build and solve a single exact MCMF network where:
    - All direct 0-cost sources (single-mana AND multi-mana like Sol Ring / Ancient Tomb / Vivi)
      live directly in the network (zero arbitrary source caps!).
    - All Hybrid, Phyrexian, and K'rrik pips live directly in the network (zero 2^k expansion!).
    - Active Signets and Filter lands are modeled either unlayered (with a mandatory Wave-0
      bootstrap gate + post-flow causal acyclicity verification) or in an explicit causal layer DAG.
    - CR 119.4: check life costs after reconstructing the chosen activations. *)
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
  ~(reserved_multi_ids : Ids.Card_instance_id.Set.t)
  : (Payment_plan.t * int * bool) option
  =
  let g = Mcmf.create () in
  let src_n = Mcmf.add_node g in
  let sink_n = Mcmf.add_node g in
  let big_cap = 10_000 in
  let has_sig = not (List.is_empty active_signets) in
  let has_flt = not (List.is_empty active_filters) in
  let has_any_tr = has_sig || has_flt in
  (* Layers:
     - Unlayered:
         Layer 0 = Wave 0 (pool + direct 0-cost sources)
         Layer 1 (if has_any_tr) = Transformer output bus (Wave 0 forwards to Layer 1)
     - Layered [f1; ...; fr]:
         Layer 0 = Wave 0
         Layer 1 = post-Signets-pre (if has_sig)
         Layer 1+i = post f_i (i = 1..r)
         Last layer = final bus (if has_sig, Signets may also sit after filters, handled via Layer 1) *)
  let layer_filters =
    match filter_mode with
    | Unlayered -> []
    | Layered fs -> fs
  in
  let num_layers =
    match filter_mode with
    | Unlayered -> if has_any_tr then 2 else 1
    | Layered fs -> 1 + (if has_sig then 1 else 0) + List.length fs
  in
  let bus = Array.init num_layers ~f:(fun _ -> Array.init 6 ~f:(fun _ -> Mcmf.add_node g)) in
  let final_bus = bus.(num_layers - 1) in
  let spend, payment = track_payment g final_bus in
  for l = 0 to num_layers - 2 do
    for s = 0 to 5 do
      ignore (Mcmf.add_edge g ~from:bus.(l).(s) ~to_:bus.(l + 1).(s) ~cap:big_cap ~cost:0 : Mcmf.edge)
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
      spend s ~to_:spell_sym_sinks.(s) ~cap:req_counts.(s) ~cost:0;
      ignore (Mcmf.add_edge g ~from:spell_sym_sinks.(s) ~to_:sink_n ~cap:req_counts.(s) ~cost:0 : Mcmf.edge);
      total_demand := !total_demand + req_counts.(s))
  done;
  (* Hybrid sinks (directly in network — zero 2^H branching!) *)
  let hybrid_sinks =
    List.map cost.hybrid ~f:(fun (c1, c2) ->
      let hnode = Mcmf.add_node g in
      spend (color_idx c1) ~to_:hnode ~cap:1 ~cost:0;
      if not (Card.Color.equal c1 c2)
      then spend (color_idx c2) ~to_:hnode ~cap:1 ~cost:0;
      ignore (Mcmf.add_edge g ~from:hnode ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
      total_demand := !total_demand + 1;
      c1, c2, hnode)
  in
  (* Phyrexian + K'rrik sinks (directly in network — zero 2^P branching!) *)
  let phy_life_cap = Int.max 0 (Int.min max_phy_life_pips (budget.available / 2)) in
  let phy_life_node = Mcmf.add_node g in
  if phy_life_cap > 0 && not (List.is_empty !phy_cols)
  then ignore (Mcmf.add_edge g ~from:src_n ~to_:phy_life_node ~cap:phy_life_cap ~cost:0 : Mcmf.edge);
  let phy_life_edges = ref [] in
  let phy_sinks =
    List.map !phy_cols ~f:(fun col ->
      let pnode = Mcmf.add_node g in
      spend (color_idx col) ~to_:pnode ~cap:1 ~cost:0;
      if phy_life_cap > 0
      then (
        let le = Mcmf.add_edge g ~from:phy_life_node ~to_:pnode ~cap:1 ~cost:(phyrexian_penalty budget) in
        phy_life_edges := le :: !phy_life_edges);
      ignore (Mcmf.add_edge g ~from:pnode ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
      total_demand := !total_demand + 1;
      col, pnode)
  in
  (* Generic sink *)
  let generic_sink = Mcmf.add_node g in
  if generic_needed > 0
  then (
    for s = 0 to 5 do
      let c = if s = 5 then 0 else 1 in
      spend s ~to_:generic_sink ~cap:generic_needed ~cost:c
    done;
    ignore (Mcmf.add_edge g ~from:generic_sink ~to_:sink_n ~cap:generic_needed ~cost:0 : Mcmf.edge);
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
  let sig_records = ref [] in
  let flt_records = ref [] in
  let _wave0_to_tr_edges = ref [] in
  (match filter_mode with
   | Unlayered when has_any_tr ->
     (* Wave-0 bootstrap gate for Signets: at least 1 unit of mana MUST come from Wave 0 into
        the Signets so no self-bootstrapping cycle of Signets can ever form (Signet Acyclicity
        Theorem). When [not has_sig], Unlayered is used solely as a sound necessary-condition
        pre-filter before exact Layered DAG checks, so no extra demand node is added. *)
     let sig_layer = bus.(1) in
     if has_sig
     then (
       let total_sig_in =
         List.sum (module Int) active_signets ~f:(fun s -> s.activation_generic)
       in
       let boot_node = Mcmf.add_node g in
       for s = 0 to 5 do
         ignore (Mcmf.add_edge g ~from:bus.(0).(s) ~to_:boot_node ~cap:1 ~cost:0 : Mcmf.edge)
       done;
       ignore (Mcmf.add_edge g ~from:boot_node ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
       total_demand := !total_demand + 1;
       let rem_sig_in = total_sig_in - 1 in
       if rem_sig_in > 0
       then (
         let sig_in_node = Mcmf.add_node g in
         for s = 0 to 5 do
           ignore (Mcmf.add_edge g ~from:bus.(1).(s) ~to_:sig_in_node ~cap:rem_sig_in ~cost:0 : Mcmf.edge)
         done;
         ignore (Mcmf.add_edge g ~from:sig_in_node ~to_:sink_n ~cap:rem_sig_in ~cost:0 : Mcmf.edge);
         total_demand := !total_demand + rem_sig_in);
       List.iter active_signets ~f:(fun s ->
         let e1 =
           Mcmf.add_edge g ~from:src_n ~to_:sig_layer.(color_idx s.first) ~cap:1 ~cost:15
         in
         let e2 =
           Mcmf.add_edge g ~from:src_n ~to_:sig_layer.(color_idx s.second) ~cap:1 ~cost:0
         in
         sig_records := (s, e1, e2) :: !sig_records));
     List.iter active_filters ~f:(fun f ->
       let ca = color_idx f.color_a in
       let cb = color_idx f.color_b in
       let fin = Mcmf.add_node g in
       let ea_in = Mcmf.add_edge g ~from:bus.(1).(ca) ~to_:fin ~cap:1 ~cost:0 in
       let in_edges = ref [ ca, ea_in ] in
       if ca <> cb
       then (
         let eb_in = Mcmf.add_edge g ~from:bus.(1).(cb) ~to_:fin ~cap:1 ~cost:0 in
         in_edges := (cb, eb_in) :: !in_edges);
       ignore (Mcmf.add_edge g ~from:fin ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
       total_demand := !total_demand + 1;
       let fout = Mcmf.add_node g in
       ignore (Mcmf.add_edge g ~from:src_n ~to_:fout ~cap:2 ~cost:20 : Mcmf.edge);
       let ea_out = Mcmf.add_edge g ~from:fout ~to_:bus.(1).(ca) ~cap:2 ~cost:0 in
       let eb_out =
         if ca = cb
         then None
         else Some (Mcmf.add_edge g ~from:fout ~to_:bus.(1).(cb) ~cap:2 ~cost:0)
       in
       flt_records := (f, !in_edges, ea_out, eb_out) :: !flt_records)
   | Layered _ ->
     let cur_layer = ref 0 in
     if has_sig
     then (
       let sig_out_layer = !cur_layer + 1 in
       let total_sig_in =
         List.sum (module Int) active_signets ~f:(fun s -> s.activation_generic)
       in
       (* 1 mandatory unit from Wave 0 -> first Signet *)
       let boot = Mcmf.add_node g in
       for s = 0 to 5 do
         ignore (Mcmf.add_edge g ~from:bus.(0).(s) ~to_:boot ~cap:1 ~cost:0 : Mcmf.edge)
       done;
       ignore (Mcmf.add_edge g ~from:boot ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
       total_demand := !total_demand + 1;
       let rem = total_sig_in - 1 in
       if rem > 0
       then (
         let sin_n = Mcmf.add_node g in
         for s = 0 to 5 do
           ignore (Mcmf.add_edge g ~from:bus.(sig_out_layer).(s) ~to_:sin_n ~cap:rem ~cost:0 : Mcmf.edge)
         done;
         ignore (Mcmf.add_edge g ~from:sin_n ~to_:sink_n ~cap:rem ~cost:0 : Mcmf.edge);
         total_demand := !total_demand + rem);
       List.iter active_signets ~f:(fun s ->
         let e1 =
           Mcmf.add_edge g ~from:src_n ~to_:bus.(sig_out_layer).(color_idx s.first) ~cap:1 ~cost:15
         in
         let e2 =
           Mcmf.add_edge g ~from:src_n ~to_:bus.(sig_out_layer).(color_idx s.second) ~cap:1 ~cost:0
         in
         sig_records := (s, e1, e2) :: !sig_records);
       cur_layer := sig_out_layer);
     List.iter layer_filters ~f:(fun f ->
       let lin = !cur_layer in
       let lout = lin + 1 in
       let ca = color_idx f.color_a in
       let cb = color_idx f.color_b in
       let fin = Mcmf.add_node g in
       let ea_in = Mcmf.add_edge g ~from:bus.(lin).(ca) ~to_:fin ~cap:1 ~cost:0 in
       let in_edges = ref [ ca, ea_in ] in
       if ca <> cb
       then (
         let eb_in = Mcmf.add_edge g ~from:bus.(lin).(cb) ~to_:fin ~cap:1 ~cost:0 in
         in_edges := (cb, eb_in) :: !in_edges);
       ignore (Mcmf.add_edge g ~from:fin ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
       total_demand := !total_demand + 1;
       let fout = Mcmf.add_node g in
       ignore (Mcmf.add_edge g ~from:src_n ~to_:fout ~cap:2 ~cost:20 : Mcmf.edge);
       let ea_out = Mcmf.add_edge g ~from:fout ~to_:bus.(lout).(ca) ~cap:2 ~cost:0 in
       let eb_out =
         if ca = cb
         then None
         else Some (Mcmf.add_edge g ~from:fout ~to_:bus.(lout).(cb) ~cap:2 ~cost:0)
       in
       flt_records := (f, !in_edges, ea_out, eb_out) :: !flt_records;
       cur_layer := lout)
   | Unlayered -> ());
  (* Direct 0-cost sources (both single-mana AND multi-mana!) *)
  let improvise_set = Ids.Card_instance_id.Set.of_list improvise_artifacts in
  let convoke_map =
    Ids.Card_instance_id.Map.of_alist_reduce convoke_creatures ~f:(fun a _ -> a)
  in
  let handled_ids = ref active_tr_ids in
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
      List.iter hybrid_sinks ~f:(fun (c1, c2, hnode) ->
        if List.mem cols c1 ~equal:Card.Color.equal || List.mem cols c2 ~equal:Card.Color.equal
        then ignore (Mcmf.add_edge g ~from:cnode ~to_:hnode ~cap:1 ~cost:0 : Mcmf.edge));
      List.iter phy_sinks ~f:(fun (pcol, pnode) ->
        if List.mem cols pcol ~equal:Card.Color.equal
        then ignore (Mcmf.add_edge g ~from:cnode ~to_:pnode ~cap:1 ~cost:0 : Mcmf.edge));
      convoke_edges := (id, ce) :: !convoke_edges
  in
  List.iter sources ~f:(fun src ->
    if not (Set.mem !handled_ids src.source_id)
    then (
      handled_ids := Set.add !handled_ids src.source_id;
      let dmodes = direct_modes src in
      let max_amt =
        List.fold dmodes ~init:0 ~f:(fun acc (_, amt, _, _, _, _) -> Int.max acc amt)
      in
      if max_amt >= 2
      then (
        (* Multi-mana source (Sol Ring, Ancient Tomb, Vivi, etc.) — directly in MCMF! *)
        if Set.mem reserved_multi_ids src.source_id
        then (
          (* Reserved strictly for leave_open (only branched for colored multi-mana like Vivi) *)
          let rnode = Mcmf.add_node g in
          ignore (Mcmf.add_edge g ~from:src_n ~to_:rnode ~cap:1 ~cost:0 : Mcmf.edge);
          List.iteri Card.Color.all ~f:(fun ci col ->
            if lo_counts.(ci) > 0 && can_reserve_color src col
            then ignore (Mcmf.add_edge g ~from:rnode ~to_:leave_open_sinks.(ci) ~cap:1 ~cost:0 : Mcmf.edge)))
        else (
          let mode_recs =
            List.filter_map dmodes ~f:(fun (options, amount, life_cost, self_damage, sacrifice_self, tap_self) ->
              if forbid_one_life_sources && life_cost > 0
              then None
              else (
                let pen =
                  5
                  + (if not tap_self then 40 else 0)
                  + (if sacrifice_self then 1000 else 0)
                  + life_penalty budget src.source_id ~amount life_cost self_damage
                in
                let mnode = Mcmf.add_node g in
                ignore (Mcmf.add_edge g ~from:src_n ~to_:mnode ~cap:amount ~cost:pen : Mcmf.edge);
                let sym_edges =
                  production_edges g ~from:mnode ~bus:bus.(0) options amount
                in
                Some (options, amount, life_cost, self_damage, sacrifice_self, tap_self, sym_edges)))
          in
          if not (List.is_empty mode_recs)
          then direct_records := (src, mode_recs) :: !direct_records))
      else (
        (* Single-mana source (or non-mana Signet/Filter/etc.) *)
        let snode = Mcmf.add_node g in
        ignore (Mcmf.add_edge g ~from:src_n ~to_:snode ~cap:1 ~cost:0 : Mcmf.edge);
        List.iteri Card.Color.all ~f:(fun ci col ->
          if lo_counts.(ci) > 0 && can_reserve_color src col
          then ignore (Mcmf.add_edge g ~from:snode ~to_:leave_open_sinks.(ci) ~cap:1 ~cost:0 : Mcmf.edge));
        let mode_recs =
          List.filter_map dmodes ~f:(fun (options, amount, life_cost, self_damage, sacrifice_self, tap_self) ->
            if forbid_one_life_sources && life_cost > 0
            then None
            else (
              let pen =
                10
                + (if not tap_self then 40 else 0)
                + (if sacrifice_self then 1000 else 0)
                + life_penalty budget src.source_id ~amount life_cost self_damage
                + (List.length (symbols options) * 3)
              in
              let mnode = Mcmf.add_node g in
              ignore (Mcmf.add_edge g ~from:snode ~to_:mnode ~cap:amount ~cost:pen : Mcmf.edge);
              let sym_edges =
                production_edges g ~from:mnode ~bus:bus.(0) options amount
              in
              Some (options, amount, life_cost, self_damage, sacrifice_self, tap_self, sym_edges)))
        in
        if not (List.is_empty mode_recs)
        then direct_records := (src, mode_recs) :: !direct_records;
        if Set.mem improvise_set src.source_id && generic_needed > 0
        then (
          let e = Mcmf.add_edge g ~from:snode ~to_:generic_sink ~cap:1 ~cost:5 in
          improvise_edges := (src.source_id, e) :: !improvise_edges);
        add_convoke_edges ~from_node:snode ~id:src.source_id)));
  (* Non-mana-source Improvise artifacts *)
  List.iter improvise_artifacts ~f:(fun aid ->
    if (not (Set.mem !handled_ids aid)) && generic_needed > 0
    then (
      handled_ids := Set.add !handled_ids aid;
      let e = Mcmf.add_edge g ~from:src_n ~to_:generic_sink ~cap:1 ~cost:2 in
      improvise_edges := (aid, e) :: !improvise_edges));
  (* Non-mana-source Convoke creatures *)
  List.iter convoke_creatures ~f:(fun (cid, _) ->
    if not (Set.mem !handled_ids cid)
    then (
      handled_ids := Set.add !handled_ids cid;
      add_convoke_edges ~from_node:src_n ~id:cid));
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
        if not (List.is_empty used_syms)
        then (
          let extra = unused_mana options ~amount used_syms in
          if lc > 0 then used_one_life_src := true;
          life_paid := !life_paid + lc;
          self_dmg := !self_dmg + sd;
          leftover := extra @ !leftover;
          activations
          := ({ Source_activation.source_id = src.source_id
              ; produced = used_syms @ extra
              ; life_cost = lc
              ; self_damage = sd
              ; sacrifice_self = sac
              ; tap_self = tap
              }
              : Source_activation.t)
             :: !activations)));
    (* Reconstruct Signet activations *)
    List.iter (List.rev !sig_records) ~f:(fun (s, e1, e2) ->
      if Mcmf.flow_used e1 = 0 then leftover := Mana_symbol.Color s.first :: !leftover;
      if Mcmf.flow_used e2 = 0 then leftover := Mana_symbol.Color s.second :: !leftover;
      activations
      := ({ Source_activation.source_id = s.src.source_id
          ; produced = [ Color s.first; Color s.second ]
          ; life_cost = 0
          ; self_damage = 0
          ; sacrifice_self = false
          ; tap_self = s.tap_self
          }
          : Source_activation.t)
         :: !activations);
    (* Reconstruct Filter land activations *)
    List.iter (List.rev !flt_records) ~f:(fun (f, _in_edges, ea_out, eb_out_opt) ->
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
          ; tap_self = f.tap_self
          }
          : Source_activation.t)
         :: !activations);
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
        }
      in
      Some (plan, cost_score, !used_one_life_src)))
;;

(** Wrapper around [solve_network] that handles the rare interaction between 1-life mana sources
    and 2-life Phyrexian pips when life is tight, plus colored multi-mana [leave_open]. *)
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
  (* Only branch on colored multi-mana sources (e.g. Vivi) that could satisfy [leave_open] *)
  let colored_lo_multis =
    if List.is_empty leave_open
    then []
    else
      List.filter sources ~f:(fun src ->
        List.exists (direct_modes src) ~f:(fun (opts, amt, _, _, _, _) ->
          amt >= 2
          && List.exists leave_open ~f:(fun col ->
               List.mem (symbols opts) (Mana_symbol.Color col) ~equal:Mana_symbol.equal)))
  in
  let rec subsets = function
    | [] -> [ Ids.Card_instance_id.Set.empty ]
    | s :: tl ->
      let rest = subsets tl in
      rest @ List.map rest ~f:(fun set -> Set.add set s.Mana_source.source_id)
  in
  let reserved_variants = subsets colored_lo_multis in
  let has_phy =
    (not (List.is_empty cost.Cr_mana_cost.phyrexian))
    || (krrik_active && List.mem cost.colored Card.Color.B ~equal:Card.Color.equal)
  in
  let try_variant reserved_multi_ids =
    let max_phy = budget.available / 2 in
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
        ~reserved_multi_ids
    with
    | Some (plan, _, _) -> Some plan
    | None ->
      if not has_phy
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
            ~reserved_multi_ids
        with
        | Some (plan, _, _) -> Some plan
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
                  ~reserved_multi_ids
              with
              | Some (plan, _, _) -> Some plan
              | None -> step (cap - 1))
          in
          step (Int.min (max_phy - 1) 4))
  in
  List.find_map reserved_variants ~f:try_variant
;;

(** Verify via direct forward causal simulation that a candidate activation of
    [active_signets] + [active_filters] from an unlayered solution has an acyclic causal
    execution order!
    Wait: for [active_filters = []], our Signet Acyclicity Theorem guarantees that
    [bootstrap_gate = 1] from Wave 0 is ALREADY 100% necessary and sufficient!
    For [active_filters <> []], we run explicit causal layered DAG orders over ONLY the
    chosen [active_filters] (after the unlayered necessary-condition check passes!). *)
let rec permutations_distinct ~key = function
  | [] -> [ [] ]
  | xs ->
    let seen = Hash_set.create (module String) in
    List.concat_mapi xs ~f:(fun i x ->
      let k = key x in
      if Hash_set.mem seen k
      then []
      else (
        Hash_set.add seen k;
        let rest = List.filteri xs ~f:(fun j _ -> j <> i) in
        List.map (permutations_distinct ~key rest) ~f:(fun tl -> x :: tl)))
;;

let filter_pair_key (f : filter_info) =
  let a = color_idx f.color_a in
  let b = color_idx f.color_b in
  sprintf "%d:%d" (Int.min a b) (Int.max a b)
;;

(** Compute which Filter lands have at least one color reachable from Wave 0 (+ Signet colors
    when [include_signets] is true). *)
let reachable_filters ~pool ~sources ~signets ~filters ~include_signets =
  let wave0_has_any = ref (Mana_pool.total pool > 0) in
  let reached = Array.create ~len:5 false in
  List.iter Card.Color.all ~f:(fun col ->
    if Mana_pool.get pool (Color col) > 0 then reached.(color_idx col) <- true);
  List.iter sources ~f:(fun src ->
    List.iter (direct_modes src) ~f:(fun (opts, amt, _, _, _, _) ->
      if amt > 0
      then (
        wave0_has_any := true;
        List.iter (symbols opts) ~f:(function
          | Color c -> reached.(color_idx c) <- true
          | Colorless -> ()))));
  if include_signets && !wave0_has_any
  then
    List.iter signets ~f:(fun s ->
      reached.(color_idx s.first) <- true;
      reached.(color_idx s.second) <- true);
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
    Mana_pool.total pool
    + List.sum (module Int) sources ~f:(fun (src : Mana_source.t) ->
        if Set.mem active_tr_ids src.source_id
        then 0
        else
          List.fold (direct_modes src) ~init:0 ~f:(fun acc (_, amt, _, _, _, _) -> Int.max acc amt))
  in
  let tr_net =
    List.sum (module Int) active_signets ~f:(fun s -> 2 - s.activation_generic)
    + List.length active_filters
  in
  let extra_nonmana =
    List.length delve_cards + List.length improvise_artifacts + List.length convoke_creatures
  in
  let phy_count =
    List.length cost.Cr_mana_cost.phyrexian
    + if krrik_active then List.count cost.colored ~f:(Card.Color.equal Card.Color.B) else 0
  in
  let max_phy_life = Int.min phy_count (life_available / 2) in
  let total_need =
    List.length cost.colored
    + cost.colorless
    + List.length cost.hybrid
    + List.length cost.phyrexian
    + generic_needed
    + List.length leave_open
  in
  direct_cap + tr_net + extra_nonmana + max_phy_life >= total_need
;;

(** Given a feasible Signet set (by Signet Monotonicity, activating all Signets succeeded),
    greedily drop any Signets that aren't needed so we don't tap extra Signets needlessly. *)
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

let find_payment
  ~pool ~sources ~(cost : Cr_mana_cost.t) ~x ~leave_open ~budget ~krrik_active
  ~delve_cards ~improvise_artifacts ~convoke_creatures
  =
  let life_available = budget.available in
  let generic_needed = cost.generic + (cost.x_count * Int.max 0 x) in
  let signets = extract_signets sources in
  let filters = extract_filters sources in
  let run_one ~active_signets ~active_filters ~filter_mode =
    if not
         (quick_mana_upper_bound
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
    else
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
  (* Step 1: Fast path — 0 Signets, 0 Filter-mode activations (all filters still work as {T}: Add {C}) *)
  match run_one ~active_signets:[] ~active_filters:[] ~filter_mode:Unlayered with
  | Some _ as ok -> ok
  | None ->
    (* Step 2: All Signets enabled (exact via Signet Acyclicity + Monotonicity Theorem; 0 caps!) *)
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
       (* Step 3: Activate >= 1 Filter land in filter mode (increasing subset size, early exit!).
          For each filter subset, we try:
          (a) 0 Signets (exact layered DAG over chosen filters; skipped if unlayered check fails),
          (b) All Signets enabled (exact layered DAG with Signets before filters, plus unlayered
              necessary-condition check to prune unpayable cases in O(1) calls).
          Note: if a Filter land must feed a Signet (e.g. Plains -> Mystic Gate -> Orzhov Signet
          for {W}{W}{B}), we also check the 2-stage order [Filters -> Signets]! *)
       let solve_filter_subset ~active_signets flts =
         (* Fast unlayered necessary-condition check when |flts| >= 2 to skip unpayable subsets in 1 call *)
         let unlayered_ok =
           if List.length flts <= 1
           then true
           else
             Option.is_some
               (run_one ~active_signets ~active_filters:flts ~filter_mode:Unlayered)
         in
         if not unlayered_ok
         then None
         else (
           (* Try distinct topological orders of [flts] (at most k! for distinct color pairs,
              typically 1-6, and only reached when unlayered check ALREADY succeeded!). *)
           let orders =
             if List.length flts <= 4
             then permutations_distinct ~key:filter_pair_key flts
             else [ flts ]
           in
           let try_orders sigs =
             List.find_map orders ~f:(fun ord ->
               run_one ~active_signets:sigs ~active_filters:ord ~filter_mode:(Layered ord))
           in
           match try_orders active_signets with
           | Some plan ->
             Some
               (if List.is_empty active_signets
                then plan
                else prune_signets ~try_signets:try_orders plan active_signets)
           | None ->
             (* Edge case: a Filter runs BEFORE Signets (e.g. Plains -> Mystic Gate(W,U) -> {W,U},
                then U -> Orzhov Signet(W,B) -> {W,W,B}!). Check Wave0 -> Filters -> Signets! *)
             if List.is_empty active_signets
             then None
             else
               List.find_map orders ~f:(fun ord ->
                 (* Build a tiny network where [ord] runs at layers 1..r BEFORE Signets at layer r+1 *)
                 let run_flt_then_sig sigs =
                   let g = Mcmf.create () in
                   let src_n = Mcmf.add_node g in
                   let sink_n = Mcmf.add_node g in
                   let r = List.length ord in
                   let num_l = r + 2 in
                   let bus =
                     Array.init num_l ~f:(fun _ -> Array.init 6 ~f:(fun _ -> Mcmf.add_node g))
                   in
                   let final_bus = bus.(num_l - 1) in
                   let spend, payment = track_payment g final_bus in
                   for l = 0 to num_l - 2 do
                     for s = 0 to 5 do
                       ignore (Mcmf.add_edge g ~from:bus.(l).(s) ~to_:bus.(l + 1).(s) ~cap:10_000 ~cost:0 : Mcmf.edge)
                     done
                   done;
                   let total_demand = ref 0 in
                   let fixed_syms = ref (List.init cost.colorless ~f:(fun _ -> Mana_symbol.Colorless)) in
                   let phy_cols = ref cost.phyrexian in
                   List.iter cost.colored ~f:(fun c ->
                     if krrik_active && Card.Color.equal c B
                     then phy_cols := B :: !phy_cols
                     else fixed_syms := Mana_symbol.Color c :: !fixed_syms);
                   let req_counts = Array.create ~len:6 0 in
                   List.iter !fixed_syms ~f:(fun s -> req_counts.(sym_idx s) <- req_counts.(sym_idx s) + 1);
                   for s = 0 to 5 do
                     if req_counts.(s) > 0
                     then (
                       spend s ~to_:sink_n ~cap:req_counts.(s) ~cost:0;
                       total_demand := !total_demand + req_counts.(s))
                   done;
                   List.iter cost.hybrid ~f:(fun (c1, c2) ->
                     let hn = Mcmf.add_node g in
                     spend (color_idx c1) ~to_:hn ~cap:1 ~cost:0;
                     if not (Card.Color.equal c1 c2)
                     then spend (color_idx c2) ~to_:hn ~cap:1 ~cost:0;
                     ignore (Mcmf.add_edge g ~from:hn ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
                     total_demand := !total_demand + 1);
                   let phy_life_cap = Int.max 0 (life_available / 2) in
                   let phy_life_node = Mcmf.add_node g in
                   if phy_life_cap > 0 && not (List.is_empty !phy_cols)
                   then ignore (Mcmf.add_edge g ~from:src_n ~to_:phy_life_node ~cap:phy_life_cap ~cost:0 : Mcmf.edge);
                   let phy_edges =
                     List.map !phy_cols ~f:(fun col ->
                       let pn = Mcmf.add_node g in
                       spend (color_idx col) ~to_:pn ~cap:1 ~cost:0;
                       let le =
                         if phy_life_cap > 0
                         then Some (Mcmf.add_edge g ~from:phy_life_node ~to_:pn ~cap:1 ~cost:(phyrexian_penalty budget))
                         else None
                       in
                       ignore (Mcmf.add_edge g ~from:pn ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
                       total_demand := !total_demand + 1;
                       le)
                   in
                   let generic_sink = Mcmf.add_node g in
                   if generic_needed > 0
                   then (
                     for s = 0 to 5 do
                       spend s ~to_:generic_sink ~cap:generic_needed ~cost:(if s = 5 then 0 else 1)
                     done;
                     ignore (Mcmf.add_edge g ~from:generic_sink ~to_:sink_n ~cap:generic_needed ~cost:0 : Mcmf.edge);
                     total_demand := !total_demand + generic_needed);
                   let lo_counts = Array.create ~len:5 0 in
                   List.iter leave_open ~f:(fun col -> lo_counts.(color_idx col) <- lo_counts.(color_idx col) + 1);
                   let lo_sinks = Array.init 5 ~f:(fun _ -> Mcmf.add_node g) in
                   for c = 0 to 4 do
                     if lo_counts.(c) > 0
                     then (
                       ignore (Mcmf.add_edge g ~from:lo_sinks.(c) ~to_:sink_n ~cap:lo_counts.(c) ~cost:0 : Mcmf.edge);
                       total_demand := !total_demand + lo_counts.(c))
                   done;
                   let pool_edges =
                     List.filter_map all_symbols ~f:(fun sym ->
                       let avail = Mana_pool.get pool sym in
                       if avail > 0
                       then Some (sym, Mcmf.add_edge g ~from:src_n ~to_:bus.(0).(sym_idx sym) ~cap:avail ~cost:0)
                       else None)
                   in
                   (* Filters at layers 1..r *)
                   let flt_recs =
                     List.mapi ord ~f:(fun i f ->
                       let ca = color_idx f.color_a in
                       let cb = color_idx f.color_b in
                       let fin = Mcmf.add_node g in
                       ignore (Mcmf.add_edge g ~from:bus.(i).(ca) ~to_:fin ~cap:1 ~cost:0 : Mcmf.edge);
                       if ca <> cb
                       then ignore (Mcmf.add_edge g ~from:bus.(i).(cb) ~to_:fin ~cap:1 ~cost:0 : Mcmf.edge);
                       ignore (Mcmf.add_edge g ~from:fin ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
                       total_demand := !total_demand + 1;
                       let fout = Mcmf.add_node g in
                       ignore (Mcmf.add_edge g ~from:src_n ~to_:fout ~cap:2 ~cost:20 : Mcmf.edge);
                       let ea = Mcmf.add_edge g ~from:fout ~to_:bus.(i + 1).(ca) ~cap:2 ~cost:0 in
                       let eb =
                         if ca = cb then None else Some (Mcmf.add_edge g ~from:fout ~to_:bus.(i + 1).(cb) ~cap:2 ~cost:0)
                       in
                       f, ea, eb)
                   in
                   (* Signets at final layer r+1, with >=1 input from bus.(r) *)
                   let tot_sig_in = List.sum (module Int) sigs ~f:(fun s -> s.activation_generic) in
                   let boot = Mcmf.add_node g in
                   for s = 0 to 5 do
                     ignore (Mcmf.add_edge g ~from:bus.(r).(s) ~to_:boot ~cap:1 ~cost:0 : Mcmf.edge)
                   done;
                   ignore (Mcmf.add_edge g ~from:boot ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
                   total_demand := !total_demand + 1;
                   if tot_sig_in > 1
                   then (
                     let sn = Mcmf.add_node g in
                     for s = 0 to 5 do
                       ignore (Mcmf.add_edge g ~from:final_bus.(s) ~to_:sn ~cap:(tot_sig_in - 1) ~cost:0 : Mcmf.edge)
                     done;
                     ignore (Mcmf.add_edge g ~from:sn ~to_:sink_n ~cap:(tot_sig_in - 1) ~cost:0 : Mcmf.edge);
                     total_demand := !total_demand + tot_sig_in - 1);
                   let sig_recs =
                     List.map sigs ~f:(fun s ->
                       let e1 = Mcmf.add_edge g ~from:src_n ~to_:final_bus.(color_idx s.first) ~cap:1 ~cost:15 in
                       let e2 = Mcmf.add_edge g ~from:src_n ~to_:final_bus.(color_idx s.second) ~cap:1 ~cost:0 in
                       s, e1, e2)
                   in
                   let tr_ids =
                     List.map sigs ~f:(fun s -> s.src.source_id)
                     @ List.map ord ~f:(fun f -> f.src.source_id)
                     |> Ids.Card_instance_id.Set.of_list
                   in
                   let direct_recs = ref [] in
                   List.iter sources ~f:(fun (src : Mana_source.t) ->
                     if not (Set.mem tr_ids src.source_id)
                     then (
                       let dmodes = direct_modes src in
                       let max_amt =
                         List.fold dmodes ~init:0 ~f:(fun acc (_, a, _, _, _, _) -> Int.max acc a)
                       in
                       let snode = Mcmf.add_node g in
                       ignore (Mcmf.add_edge g ~from:src_n ~to_:snode ~cap:(Int.max 1 max_amt) ~cost:0 : Mcmf.edge);
                       if max_amt <= 1
                       then
                         List.iteri Card.Color.all ~f:(fun ci col ->
                           if lo_counts.(ci) > 0 && can_reserve_color src col
                           then ignore (Mcmf.add_edge g ~from:snode ~to_:lo_sinks.(ci) ~cap:1 ~cost:0 : Mcmf.edge));
                       let mrecs =
                         List.map dmodes ~f:(fun (opts, amt, lc, sd, sac, tap) ->
                           let mnode = Mcmf.add_node g in
                           ignore
                             (Mcmf.add_edge
                                g
                                ~from:snode
                                ~to_:mnode
                                ~cap:amt
                                ~cost:(10 + life_penalty budget src.source_id ~amount:amt lc sd + if sac then 1000 else 0)
                              : Mcmf.edge);
                           let se =
                             production_edges g ~from:mnode ~bus:bus.(0) opts amt
                           in
                           opts, amt, lc, sd, sac, tap, se)
                       in
                       if not (List.is_empty mrecs) then direct_recs := (src, mrecs) :: !direct_recs));
                   let delve_e =
                     if (not (List.is_empty delve_cards)) && generic_needed > 0
                     then Some (Mcmf.add_edge g ~from:src_n ~to_:generic_sink ~cap:(List.length delve_cards) ~cost:1)
                     else None
                   in
                   let flow, _ = Mcmf.run g ~src:src_n ~sink:sink_n ~max_flow:!total_demand in
                   if flow < !total_demand
                   then None
                   else (
                     let pool_spent =
                       List.concat_map pool_edges ~f:(fun (sym, e) ->
                         List.init (Mcmf.flow_used e) ~f:(fun _ -> sym))
                     in
                     let life_paid =
                       ref
                         (List.sum (module Int) phy_edges ~f:(function
                            | Some e -> Mcmf.flow_used e * 2
                            | None -> 0))
                     in
                     let self_dmg = ref 0 in
                     let acts = ref [] in
                     let leftover = ref [] in
                     List.iter (List.rev !direct_recs) ~f:(fun (src, mrecs) ->
                       List.iter mrecs ~f:(fun (opts, amt, lc, sd, sac, tap, se) ->
                         let used =
                           List.concat_map se ~f:(fun (sym, e) ->
                             List.init (Mcmf.flow_used e) ~f:(fun _ -> sym))
                         in
                         if not (List.is_empty used)
                         then (
                           let extra = unused_mana opts ~amount:amt used in
                           life_paid := !life_paid + lc;
                           self_dmg := !self_dmg + sd;
                           leftover := extra @ !leftover;
                           acts
                           := ({ Source_activation.source_id = src.source_id
                               ; produced = used @ extra
                               ; life_cost = lc
                               ; self_damage = sd
                               ; sacrifice_self = sac
                               ; tap_self = tap
                               }
                               : Source_activation.t)
                              :: !acts)));
                     List.iter flt_recs ~f:(fun (f, ea, eb_opt) ->
                       let na = Mcmf.flow_used ea in
                       let nb = Option.value_map eb_opt ~default:0 ~f:Mcmf.flow_used in
                       let used =
                         List.init na ~f:(fun _ -> Mana_symbol.Color f.color_a)
                         @ List.init nb ~f:(fun _ -> Mana_symbol.Color f.color_b)
                       in
                       let extra = List.init (Int.max 0 (2 - na - nb)) ~f:(fun _ -> Mana_symbol.Color f.color_a) in
                       leftover := extra @ !leftover;
                       acts
                       := ({ Source_activation.source_id = f.src.source_id
                           ; produced = used @ extra
                           ; life_cost = 0
                           ; self_damage = 0
                           ; sacrifice_self = false
                           ; tap_self = f.tap_self
                           }
                           : Source_activation.t)
                          :: !acts);
                     List.iter sig_recs ~f:(fun (s, e1, e2) ->
                       if Mcmf.flow_used e1 = 0 then leftover := Mana_symbol.Color s.first :: !leftover;
                       if Mcmf.flow_used e2 = 0 then leftover := Mana_symbol.Color s.second :: !leftover;
                       acts
                       := ({ Source_activation.source_id = s.src.source_id
                           ; produced = [ Color s.first; Color s.second ]
                           ; life_cost = 0
                           ; self_damage = 0
                           ; sacrifice_self = false
                           ; tap_self = s.tap_self
                           }
                           : Source_activation.t)
                          :: !acts);
                     if not (within_budget budget ~paid:!life_paid ~activations:!acts)
                     then None
                     else (
                       let delve_exile =
                         match delve_e with
                         | None -> []
                         | Some e -> List.take delve_cards (Mcmf.flow_used e)
                       in
                       let final_acts = List.rev !acts in
                       let colors_spent, total_mana_spent = payment () in
                       Some
                         { Payment_plan.pool_spent
                         ; activations = final_acts
                         ; delve_exile
                         ; improvise_tap = []
                         ; convoke_tap = []
                         ; life_paid = !life_paid
                         ; self_damage_taken = !self_dmg
                         ; colors_spent
                         ; total_mana_spent
                         ; leftover_to_pool = !leftover
                         }))
                 in
                 match run_flt_then_sig active_signets with
                 | None -> None
                 | Some plan -> Some (prune_signets ~try_signets:run_flt_then_sig plan active_signets)))
       in
       if List.is_empty filters
       then None
       else (
         let reach_no_sig =
           reachable_filters ~pool ~sources ~signets ~filters ~include_signets:false
         in
         let reach_with_sig =
           if List.is_empty signets
           then []
           else reachable_filters ~pool ~sources ~signets ~filters ~include_signets:true
         in
         let max_k = Int.max (List.length reach_no_sig) (List.length reach_with_sig) in
         let rec try_size k =
           if k > max_k
           then None
           else (
             let from_no_sig =
               if k <= List.length reach_no_sig
               then
                 List.find_map
                   (choose_k_distinct ~key:filter_pair_key k reach_no_sig)
                   ~f:(solve_filter_subset ~active_signets:[])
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
                     ~f:(solve_filter_subset ~active_signets:signets)
                 else None
               in
               (match from_with_sig with
                | Some _ as ok -> ok
                | None -> try_size (k + 1)))
         in
         try_size 1))
;;

(* The network prices mana units, but a Tomb deals two damage even
   when spending just one. On a life shortfall, try without costly
   multi-mana activations, then admit distinct sets of them. The only
   registered such source is Ancient Tomb. Its copies are interchangeable. *)
let retry_multi_mana_sources sources budget ~find =
  let costly (src : Mana_source.t) = function
    | Mana_mode.Produce_choice { amount; life_cost; self_damage; _ } ->
      amount > 1 && (life_cost > 0 || (self_damage > 0 && budget.damage_loss src.source_id self_damage > 0))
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
  ?(x = 0)
  ?(leave_open = [])
  ?(life_available = 40)
  ?(life_due = 0)
  ?(damage_loss = fun _ amount -> amount)
  ?(krrik_active = false)
  ?(delve_cards = [])
  ?(improvise_artifacts = [])
  ?(convoke_creatures = [])
  ()
  =
  let available = life_available - life_due + max_mana_life_gain ~damage_loss sources in
  let budget =
    { available; initial = life_available; due_after_mana = life_due; damage_loss
    ; priority = Normal; insufficient_life = false }
  in
  let find ?(sources = sources) budget =
    find_payment ~pool ~sources ~cost ~x ~leave_open ~budget ~krrik_active
      ~delve_cards ~improvise_artifacts ~convoke_creatures
  in
  if available < 0 then None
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
        List.fold s.modes ~init:0 ~f:(fun acc -> function
          | Produce_choice { amount; _ } -> Int.max acc amount
          | Produce_pair { activation_generic = 0; _ } -> Int.max acc 2
          | _ -> acc))
  in
  let signet_bonus =
    if base_mana <= 0
    then 0
    else
      List.count sources ~f:(fun (s : Mana_source.t) ->
        List.exists s.modes ~f:(function
          | Produce_pair { activation_generic; _ } -> activation_generic = 1
          | _ -> false))
  in
  base_mana + signet_bonus
;;

(** Binary search for maximum affordable X (O(log X) calls instead of linear scan). *)
let max_affordable_x
  ~pool
  ~sources
  ~(cost : Cr_mana_cost.t)
  ?(reduction = 0)
  ?(life_available = 40)
  ?(life_due = 0)
  ?(damage_loss = fun _ amount -> amount)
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
          + reduction
          + List.length delve_cards
          + List.length improvise_artifacts
          + List.length convoke_creatures
          + List.length cost.phyrexian
          + if krrik_active then List.length cost.colored else 0)
         / cost.x_count)
    in
    let rec bin_search lo hi best =
      if lo > hi
      then best
      else (
        let mid = lo + ((hi - lo) / 2) in
        match
          solve_payment
            ~pool
            ~sources
            ~cost:(Cr_mana_cost.payable cost ~x:mid ~reduction)
            ~life_available ~life_due ~damage_loss
            ~krrik_active
            ~delve_cards
            ~improvise_artifacts
            ~convoke_creatures
            ()
        with
        | Some _ -> bin_search (mid + 1) hi mid
        | None -> bin_search lo (mid - 1) best)
    in
    bin_search 1 upper 0)
;;

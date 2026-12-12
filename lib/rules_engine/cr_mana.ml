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
    let options =
      if List.is_empty colors
      then [ Mana_symbol.Colorless ]
      else List.map colors ~f:(fun c -> Mana_symbol.Color c)
    in
    { source_id
    ; name
    ; modes =
        [ Produce_choice
            { options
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

(* ========================================================================= *)
(*  Exact Min-Cost Max-Flow (Successive Shortest Augmenting Path / SPFA)     *)
(* ========================================================================= *)

module Mcmf = struct
  type edge =
    { to_ : int
    ; rev : int
    ; mutable cap : int
    ; init_cap : int
    ; cost : int
    }

  type graph =
    { mutable adj : edge list Array.t
    ; mutable num_nodes : int
    }

  let create () = { adj = Array.create ~len:64 []; num_nodes = 0 }

  let ensure_cap g n =
    if n > Array.length g.adj
    then (
      let new_len = Int.max n (Array.length g.adj * 2) in
      let next = Array.create ~len:new_len [] in
      Array.blit ~src:g.adj ~src_pos:0 ~dst:next ~dst_pos:0 ~len:(Array.length g.adj);
      g.adj <- next)
  ;;

  let add_node g =
    let id = g.num_nodes in
    g.num_nodes <- id + 1;
    ensure_cap g g.num_nodes;
    id
  ;;

  let add_edge g ~from ~to_ ~cap ~cost =
    let rev_from = List.length g.adj.(from) in
    let rev_to = List.length g.adj.(to_) in
    let fwd = { to_; rev = rev_to; cap; init_cap = cap; cost } in
    let bwd = { to_ = from; rev = rev_from; cap = 0; init_cap = 0; cost = -cost } in
    g.adj.(from) <- g.adj.(from) @ [ fwd ];
    g.adj.(to_) <- g.adj.(to_) @ [ bwd ];
    fwd
  ;;

  let flow_used (e : edge) = e.init_cap - e.cap

  let run g ~src ~sink ~max_flow =
    let n = g.num_nodes in
    let inf = 1_000_000_000 in
    let adj_arr = Array.init n ~f:(fun i -> Array.of_list g.adj.(i)) in
    let total_flow = ref 0 in
    let total_cost = ref 0 in
    let continue = ref true in
    while !continue && !total_flow < max_flow do
      let dist = Array.create ~len:n inf in
      let in_queue = Array.create ~len:n false in
      let prev_node = Array.create ~len:n (-1) in
      let prev_edge = Array.create ~len:n (-1) in
      let q = Queue.create () in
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

let can_reserve_color (src : Mana_source.t) (col : Card.Color.t) =
  List.exists src.modes ~f:(function
    | Produce_choice { options; amount; _ } ->
      amount > 0 && List.mem options (Mana_symbol.Color col) ~equal:Mana_symbol.equal
    | Produce_pair { first; second; _ } ->
      Card.Color.equal first col || Card.Color.equal second col
    | Filter_pair { color_a; color_b; _ } ->
      Card.Color.equal color_a col || Card.Color.equal color_b col)
;;

type transformer_kind =
  | Tr_signet of
      { src : Mana_source.t
      ; first : Card.Color.t
      ; second : Card.Color.t
      ; activation_generic : int
      ; tap_self : bool
      }
  | Tr_filter of
      { src : Mana_source.t
      ; color_a : Card.Color.t
      ; color_b : Card.Color.t
      ; tap_self : bool
      }

type multi_kind =
  { src : Mana_source.t
  ; options : Mana_symbol.t list
  ; amount : int
  ; life_cost : int
  ; self_damage : int
  ; sacrifice_self : bool
  ; tap_self : bool
  }

let transformer_src = function
  | Tr_signet { src; _ } | Tr_filter { src; _ } -> src
;;

let extract_transformers (sources : Mana_source.t list) =
  List.filter_map sources ~f:(fun src ->
    List.find_map src.modes ~f:(function
      | Produce_pair { first; second; activation_generic; tap_self } ->
        Some (Tr_signet { src; first; second; activation_generic; tap_self })
      | Filter_pair { color_a; color_b; tap_self } ->
        Some (Tr_filter { src; color_a; color_b; tap_self })
      | Produce_choice _ -> None))
;;

let extract_multi_sources (sources : Mana_source.t list) =
  List.filter_map sources ~f:(fun src ->
    List.find_map src.modes ~f:(function
      | Produce_choice { options; amount; life_cost; self_damage; sacrifice_self; tap_self }
        when amount >= 2 ->
        Some { src; options; amount; life_cost; self_damage; sacrifice_self; tap_self }
      | _ -> None))
;;

let rec ordered_subsets_up_to ~max_len xs =
  if max_len <= 0
  then [ [] ]
  else (
    let rest_lists =
      List.concat_mapi xs ~f:(fun i x ->
        let others = List.filteri xs ~f:(fun j _ -> j <> i) in
        List.map (ordered_subsets_up_to ~max_len:(max_len - 1) others) ~f:(fun tl -> x :: tl))
    in
    [] :: rest_lists)
;;

let rec subsets_up_to ~max_len = function
  | [] -> [ [] ]
  | _ when max_len <= 0 -> [ [] ]
  | x :: tl ->
    let without = subsets_up_to ~max_len tl in
    let with_x = List.map (subsets_up_to ~max_len:(max_len - 1) tl) ~f:(fun s -> x :: s) in
    without @ with_x
;;

(** Solve a concrete requirement set with a fixed causal chain of activated
    transformers [active_tr] and fixed subset of activated multi-mana sources
    [active_multi] via exact DAG Min-Cost Max-Flow. *)
let solve_dag_flow
  ~(pool : Mana_pool.t)
  ~(sources : Mana_source.t list)
  ~(active_tr : transformer_kind list)
  ~(active_multi : multi_kind list)
  ~(required_symbols : Mana_symbol.t list)
  ~(generic_needed : int)
  ~(leave_open : Card.Color.t list)
  ~(base_life_paid : int)
  ~(life_available : int)
  ~(forbid_pain : bool)
  ~(delve_cards : Ids.Card_instance_id.t list)
  ~(improvise_artifacts : Ids.Card_instance_id.t list)
  ~(convoke_creatures : (Ids.Card_instance_id.t * Card.Color.t list) list)
  : (Payment_plan.t * int) option
  =
  let multi_life =
    List.sum (module Int) active_multi ~f:(fun m -> m.life_cost)
  in
  let multi_dmg =
    List.sum (module Int) active_multi ~f:(fun m -> m.self_damage)
  in
  if (forbid_pain && (multi_life > 0 || multi_dmg > 0))
     || ((base_life_paid + multi_life + multi_dmg > 0)
         && base_life_paid + multi_life + multi_dmg >= life_available)
  then None
  else (
    let g = Mcmf.create () in
    let src_n = Mcmf.add_node g in
    let sink_n = Mcmf.add_node g in
    let k = List.length active_tr in
    let bus =
      Array.init (k + 1) ~f:(fun _ -> Array.init 6 ~f:(fun _ -> Mcmf.add_node g))
    in
    let big_cap = 10_000 in
    for l = 0 to k - 1 do
      for s = 0 to 5 do
        ignore (Mcmf.add_edge g ~from:bus.(l).(s) ~to_:bus.(l + 1).(s) ~cap:big_cap ~cost:0 : Mcmf.edge)
      done
    done;
    let spell_sym_sinks = Array.init 6 ~f:(fun _ -> Mcmf.add_node g) in
    let generic_sink = Mcmf.add_node g in
    let leave_open_sinks = Array.init 5 ~f:(fun _ -> Mcmf.add_node g) in
    let total_demand = ref 0 in
    (* Final spell colored / colorless sinks *)
    let req_counts = Array.create ~len:6 0 in
    List.iter required_symbols ~f:(fun s ->
      let idx = sym_idx s in
      req_counts.(idx) <- req_counts.(idx) + 1);
    for s = 0 to 5 do
      if req_counts.(s) > 0
      then (
        ignore (Mcmf.add_edge g ~from:bus.(k).(s) ~to_:spell_sym_sinks.(s) ~cap:req_counts.(s) ~cost:0 : Mcmf.edge);
        ignore (Mcmf.add_edge g ~from:spell_sym_sinks.(s) ~to_:sink_n ~cap:req_counts.(s) ~cost:0 : Mcmf.edge);
        total_demand := !total_demand + req_counts.(s))
    done;
    (* Generic spell sink *)
    if generic_needed > 0
    then (
      for s = 0 to 5 do
        (* Prefer spending Colorless on generic over colored mana *)
        let c = if s = 5 then 0 else 1 in
        ignore (Mcmf.add_edge g ~from:bus.(k).(s) ~to_:generic_sink ~cap:generic_needed ~cost:c : Mcmf.edge)
      done;
      ignore (Mcmf.add_edge g ~from:generic_sink ~to_:sink_n ~cap:generic_needed ~cost:0 : Mcmf.edge);
      total_demand := !total_demand + generic_needed);
    (* Leave-open sinks *)
    let lo_counts = Array.create ~len:5 0 in
    List.iter leave_open ~f:(fun col ->
      let idx = sym_idx (Color col) in
      lo_counts.(idx) <- lo_counts.(idx) + 1);
    for c = 0 to 4 do
      if lo_counts.(c) > 0
      then (
        ignore (Mcmf.add_edge g ~from:leave_open_sinks.(c) ~to_:sink_n ~cap:lo_counts.(c) ~cost:0 : Mcmf.edge);
        total_demand := !total_demand + lo_counts.(c))
    done;
    (* Floating mana pool enters Layer 0 (cost = 0, use floating mana before tapping lands!) *)
    let pool_edges =
      List.filter_map all_symbols ~f:(fun sym ->
        let avail = Mana_pool.get pool sym in
        if avail > 0
        then Some (sym, Mcmf.add_edge g ~from:src_n ~to_:bus.(0).(sym_idx sym) ~cap:avail ~cost:0)
        else None)
    in
    (* Multi-mana sources activated in Layer 0 *)
    let multi_ids =
      List.map active_multi ~f:(fun m -> m.src.source_id) |> Ids.Card_instance_id.Set.of_list
    in
    let multi_records =
      List.map active_multi ~f:(fun m ->
        let mnode = Mcmf.add_node g in
        let base_pen =
          (if m.sacrifice_self then 1000 else 0) + ((m.life_cost + m.self_damage) * 100) + 5
        in
        ignore (Mcmf.add_edge g ~from:src_n ~to_:mnode ~cap:m.amount ~cost:base_pen : Mcmf.edge);
        let opt_edges =
          List.map m.options ~f:(fun sym ->
            sym, Mcmf.add_edge g ~from:mnode ~to_:bus.(0).(sym_idx sym) ~cap:m.amount ~cost:0)
        in
        m, opt_edges)
    in
    (* Causal transformer chain: T_j takes input ONLY from bus(j-1) and outputs ONLY to bus(j) *)
    let active_tr_ids =
      List.map active_tr ~f:(fun tr -> (transformer_src tr).source_id)
      |> Ids.Card_instance_id.Set.of_list
    in
    let tr_records =
      List.mapi active_tr ~f:(fun idx tr ->
        let layer_in = idx in
        let layer_out = idx + 1 in
        match tr with
        | Tr_signet { src; first; second; activation_generic; tap_self } ->
          let in_node = Mcmf.add_node g in
          for s = 0 to 5 do
            ignore
              (Mcmf.add_edge g ~from:bus.(layer_in).(s) ~to_:in_node ~cap:activation_generic ~cost:0
               : Mcmf.edge)
          done;
          ignore (Mcmf.add_edge g ~from:in_node ~to_:sink_n ~cap:activation_generic ~cost:0 : Mcmf.edge);
          total_demand := !total_demand + activation_generic;
          let e1 = Mcmf.add_edge g ~from:src_n ~to_:bus.(layer_out).(sym_idx (Color first)) ~cap:1 ~cost:15 in
          let e2 = Mcmf.add_edge g ~from:src_n ~to_:bus.(layer_out).(sym_idx (Color second)) ~cap:1 ~cost:0 in
          `Signet (src, first, second, activation_generic, tap_self, e1, e2)
        | Tr_filter { src; color_a; color_b; tap_self } ->
          let in_node = Mcmf.add_node g in
          ignore (Mcmf.add_edge g ~from:bus.(layer_in).(sym_idx (Color color_a)) ~to_:in_node ~cap:1 ~cost:0 : Mcmf.edge);
          if not (Card.Color.equal color_a color_b)
          then ignore (Mcmf.add_edge g ~from:bus.(layer_in).(sym_idx (Color color_b)) ~to_:in_node ~cap:1 ~cost:0 : Mcmf.edge);
          ignore (Mcmf.add_edge g ~from:in_node ~to_:sink_n ~cap:1 ~cost:0 : Mcmf.edge);
          total_demand := !total_demand + 1;
          let out_node = Mcmf.add_node g in
          ignore (Mcmf.add_edge g ~from:src_n ~to_:out_node ~cap:2 ~cost:20 : Mcmf.edge);
          let ea = Mcmf.add_edge g ~from:out_node ~to_:bus.(layer_out).(sym_idx (Color color_a)) ~cap:2 ~cost:0 in
          let eb =
            if Card.Color.equal color_a color_b
            then None
            else Some (Mcmf.add_edge g ~from:out_node ~to_:bus.(layer_out).(sym_idx (Color color_b)) ~cap:2 ~cost:0)
          in
          `Filter (src, color_a, color_b, tap_self, ea, eb))
    in
    (* Single-mana 0-cost sources (plus shared improvise/convoke edges on same permanent) *)
    let improvise_set = Ids.Card_instance_id.Set.of_list improvise_artifacts in
    let convoke_map = Ids.Card_instance_id.Map.of_alist_reduce convoke_creatures ~f:(fun a _ -> a) in
    let handled_ids = ref (Set.union multi_ids active_tr_ids) in
    let single_records = ref [] in
    let improvise_edges = ref [] in
    let convoke_edges = ref [] in
    List.iter sources ~f:(fun src ->
      if not (Set.mem !handled_ids src.source_id)
      then (
        handled_ids := Set.add !handled_ids src.source_id;
        let snode = Mcmf.add_node g in
        ignore (Mcmf.add_edge g ~from:src_n ~to_:snode ~cap:1 ~cost:0 : Mcmf.edge);
        (* Leave-open reservation edges *)
        List.iteri Card.Color.all ~f:(fun ci col ->
          if lo_counts.(ci) > 0 && can_reserve_color src col
          then ignore (Mcmf.add_edge g ~from:snode ~to_:leave_open_sinks.(ci) ~cap:1 ~cost:0 : Mcmf.edge));
        (* 0-cost Produce_choice modes with amount = 1 *)
        let mode_recs =
          List.filter_map src.modes ~f:(function
            | Produce_choice { options; amount = 1; life_cost; self_damage; sacrifice_self; tap_self }
              when (not forbid_pain) || (life_cost = 0 && self_damage = 0) ->
              let pen =
                10
                + (if sacrifice_self then 1000 else 0)
                + ((life_cost + self_damage) * 100)
                + (List.length options * 3)
              in
              let mnode = Mcmf.add_node g in
              ignore (Mcmf.add_edge g ~from:snode ~to_:mnode ~cap:1 ~cost:pen : Mcmf.edge);
              let sym_edges =
                List.map options ~f:(fun sym ->
                  sym, Mcmf.add_edge g ~from:mnode ~to_:bus.(0).(sym_idx sym) ~cap:1 ~cost:0)
              in
              Some (life_cost, self_damage, sacrifice_self, tap_self, sym_edges)
            | _ -> None)
        in
        if not (List.is_empty mode_recs)
        then single_records := (src, mode_recs) :: !single_records;
        (* Shared improvise / convoke on this same permanent *)
        if Set.mem improvise_set src.source_id && generic_needed > 0
        then (
          let e = Mcmf.add_edge g ~from:snode ~to_:generic_sink ~cap:1 ~cost:5 in
          improvise_edges := (src.source_id, e) :: !improvise_edges);
        match Map.find convoke_map src.source_id with
        | Some cols ->
          let cnode = Mcmf.add_node g in
          let ce = Mcmf.add_edge g ~from:snode ~to_:cnode ~cap:1 ~cost:5 in
          if generic_needed > 0
          then ignore (Mcmf.add_edge g ~from:cnode ~to_:generic_sink ~cap:1 ~cost:0 : Mcmf.edge);
          List.iter cols ~f:(fun col ->
            let si = sym_idx (Color col) in
            if req_counts.(si) > 0
            then ignore (Mcmf.add_edge g ~from:cnode ~to_:spell_sym_sinks.(si) ~cap:1 ~cost:0 : Mcmf.edge));
          convoke_edges := (src.source_id, ce) :: !convoke_edges
        | None -> ()));
    (* Non-mana-source Improvise artifacts *)
    List.iter improvise_artifacts ~f:(fun aid ->
      if (not (Set.mem !handled_ids aid)) && generic_needed > 0
      then (
        handled_ids := Set.add !handled_ids aid;
        let e = Mcmf.add_edge g ~from:src_n ~to_:generic_sink ~cap:1 ~cost:2 in
        improvise_edges := (aid, e) :: !improvise_edges));
    (* Non-mana-source Convoke creatures *)
    List.iter convoke_creatures ~f:(fun (cid, cols) ->
      if not (Set.mem !handled_ids cid)
      then (
        handled_ids := Set.add !handled_ids cid;
        let cnode = Mcmf.add_node g in
        let ce = Mcmf.add_edge g ~from:src_n ~to_:cnode ~cap:1 ~cost:2 in
        if generic_needed > 0
        then ignore (Mcmf.add_edge g ~from:cnode ~to_:generic_sink ~cap:1 ~cost:0 : Mcmf.edge);
        List.iter cols ~f:(fun col ->
          let si = sym_idx (Color col) in
          if req_counts.(si) > 0
          then ignore (Mcmf.add_edge g ~from:cnode ~to_:spell_sym_sinks.(si) ~cap:1 ~cost:0 : Mcmf.edge));
        convoke_edges := (cid, ce) :: !convoke_edges));
    (* Delve graveyard cards -> generic spell sink *)
    let delve_edge =
      if (not (List.is_empty delve_cards)) && generic_needed > 0
      then
        Some
          (Mcmf.add_edge g ~from:src_n ~to_:generic_sink ~cap:(List.length delve_cards) ~cost:1)
      else None
    in
    let demand = !total_demand in
    let flow, cost_score = Mcmf.run g ~src:src_n ~sink:sink_n ~max_flow:demand in
    if flow < demand
    then None
    else (
      (* Reconstruct exact Payment_plan from flow *)
      let pool_spent =
        List.concat_map pool_edges ~f:(fun (sym, e) ->
          List.init (Mcmf.flow_used e) ~f:(fun _ -> sym))
      in
      let activations = ref [] in
      let leftover = ref [] in
      let life_paid = ref base_life_paid in
      let self_dmg = ref 0 in
      (* Single-mana sources *)
      List.iter (List.rev !single_records) ~f:(fun (src, mode_recs) ->
        List.iter mode_recs ~f:(fun (lc, sd, sac, tap, sym_edges) ->
          let used_syms =
            List.concat_map sym_edges ~f:(fun (sym, e) ->
              List.init (Mcmf.flow_used e) ~f:(fun _ -> sym))
          in
          if not (List.is_empty used_syms)
          then (
            life_paid := !life_paid + lc;
            self_dmg := !self_dmg + sd;
            activations
            := ({ Source_activation.source_id = src.source_id
                ; produced = used_syms
                ; life_cost = lc
                ; self_damage = sd
                ; sacrifice_self = sac
                ; tap_self = tap
                }
                : Source_activation.t)
               :: !activations)));
      (* Activated multi-mana sources *)
      List.iter multi_records ~f:(fun (m, opt_edges) ->
        let used_syms =
          List.concat_map opt_edges ~f:(fun (sym, e) ->
            List.init (Mcmf.flow_used e) ~f:(fun _ -> sym))
        in
        let unused_cnt = Int.max 0 (m.amount - List.length used_syms) in
        let default_sym = List.hd_exn m.options in
        let extra = List.init unused_cnt ~f:(fun _ -> default_sym) in
        let produced = used_syms @ extra in
        life_paid := !life_paid + m.life_cost;
        self_dmg := !self_dmg + m.self_damage;
        leftover := extra @ !leftover;
        activations
        := ({ Source_activation.source_id = m.src.source_id
            ; produced
            ; life_cost = m.life_cost
            ; self_damage = m.self_damage
            ; sacrifice_self = m.sacrifice_self
            ; tap_self = m.tap_self
            }
            : Source_activation.t)
           :: !activations);
      (* Activated transformers *)
      let tr_input_mana = ref 0 in
      List.iter tr_records ~f:(function
        | `Signet (src, first, second, act_gen, tap_self, e1, e2) ->
          tr_input_mana := !tr_input_mana + act_gen;
          if Mcmf.flow_used e1 = 0 then leftover := Mana_symbol.Color first :: !leftover;
          if Mcmf.flow_used e2 = 0 then leftover := Mana_symbol.Color second :: !leftover;
          activations
          := ({ Source_activation.source_id = src.source_id
              ; produced = [ Color first; Color second ]
              ; life_cost = 0
              ; self_damage = 0
              ; sacrifice_self = false
              ; tap_self
              }
              : Source_activation.t)
             :: !activations
        | `Filter (src, color_a, color_b, tap_self, ea, eb_opt) ->
          tr_input_mana := !tr_input_mana + 1;
          let na = Mcmf.flow_used ea in
          let nb = Option.value_map eb_opt ~default:0 ~f:Mcmf.flow_used in
          let used =
            List.init na ~f:(fun _ -> Mana_symbol.Color color_a)
            @ List.init nb ~f:(fun _ -> Mana_symbol.Color color_b)
          in
          let unused_cnt = Int.max 0 (2 - na - nb) in
          let extra = List.init unused_cnt ~f:(fun _ -> Mana_symbol.Color color_a) in
          leftover := extra @ !leftover;
          activations
          := ({ Source_activation.source_id = src.source_id
              ; produced = used @ extra
              ; life_cost = 0
              ; self_damage = 0
              ; sacrifice_self = false
              ; tap_self
              }
              : Source_activation.t)
             :: !activations);
      if (!life_paid + !self_dmg > 0) && !life_paid + !self_dmg >= life_available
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
        let colors_spent =
          let from_pool =
            List.filter_map pool_spent ~f:(function
              | Color c -> Some c
              | Colorless -> None)
          in
          let from_acts =
            List.concat_map acts ~f:(fun a ->
              List.filter_map a.produced ~f:(function
                | Color c -> Some c
                | Colorless -> None))
          in
          List.dedup_and_sort (from_pool @ from_acts) ~compare:Card.Color.compare
        in
        let total_mana_spent =
          List.length pool_spent
          + List.sum (module Int) acts ~f:(fun a -> List.length a.produced)
          - List.length !leftover
          - !tr_input_mana
        in
        Some
          ( { Payment_plan.pool_spent
            ; activations = acts
            ; delve_exile
            ; improvise_tap
            ; convoke_tap
            ; life_paid = !life_paid
            ; self_damage_taken = !self_dmg
            ; colors_spent
            ; total_mana_spent = Int.max 0 total_mana_spent
            ; leftover_to_pool = !leftover
            }
          , cost_score ))))
;;

let solve_concrete
  ~pool
  ~sources
  ~required_symbols
  ~generic_needed
  ~leave_open
  ~base_life_paid
  ~life_available
  ~delve_cards
  ~improvise_artifacts
  ~convoke_creatures
  =
  if base_life_paid > 0 && base_life_paid >= life_available
  then None
  else (
    let all_tr = extract_transformers sources in
    let all_multi = extract_multi_sources sources in
    let tr_chains = ordered_subsets_up_to ~max_len:(Int.min 4 (List.length all_tr)) all_tr in
    let multi_sets = subsets_up_to ~max_len:(Int.min 4 (List.length all_multi)) all_multi in
    let try_all ~forbid_pain =
      let best = ref None in
      List.iter multi_sets ~f:(fun active_multi ->
        List.iter tr_chains ~f:(fun active_tr ->
          match
            solve_dag_flow
              ~pool
              ~sources
              ~active_tr
              ~active_multi
              ~required_symbols
              ~generic_needed
              ~leave_open
              ~base_life_paid
              ~life_available
              ~forbid_pain
              ~delve_cards
              ~improvise_artifacts
              ~convoke_creatures
          with
          | None -> ()
          | Some (plan, score) ->
            (match !best with
             | None -> best := Some (plan, score)
             | Some (_, best_score) when score < best_score -> best := Some (plan, score)
             | Some _ -> ())));
      Option.map !best ~f:fst
    in
    match try_all ~forbid_pain:false with
    | Some _ as ok -> ok
    | None -> try_all ~forbid_pain:true)
;;

(** Expand hybrid, Phyrexian, and K'rrik alternatives into concrete (symbols, life_paid)
    variants, preferring mana payment over life payment unless mana is unavailable. *)
let expand_cost_variants (cost : Cr_mana_cost.t) ~krrik_active =
  let base_syms =
    List.init cost.colorless ~f:(fun _ -> Mana_symbol.Colorless)
    @ List.map cost.colored ~f:(fun c -> Mana_symbol.Color c)
  in
  let after_krrik =
    if not krrik_active
    then [ base_syms, 0 ]
    else (
      let non_b, bs =
        List.partition_tf base_syms ~f:(function
          | Mana_symbol.Color B -> false
          | _ -> true)
      in
      let num_b = List.length bs in
      List.init (num_b + 1) ~f:(fun life_subs ->
        let mana_b = List.init (num_b - life_subs) ~f:(fun _ -> Mana_symbol.Color B) in
        non_b @ mana_b, life_subs * 2))
  in
  let after_phyrexian =
    List.fold cost.phyrexian ~init:after_krrik ~f:(fun acc col ->
      List.concat_map acc ~f:(fun (syms, life) ->
        [ Mana_symbol.Color col :: syms, life; syms, life + 2 ]))
  in
  let after_hybrid =
    List.fold cost.hybrid ~init:after_phyrexian ~f:(fun acc (c1, c2) ->
      List.concat_map acc ~f:(fun (syms, life) ->
        [ Mana_symbol.Color c1 :: syms, life; Mana_symbol.Color c2 :: syms, life ]))
  in
  after_hybrid
;;

let solve_payment
  ~pool
  ~sources
  ~(cost : Cr_mana_cost.t)
  ?(x = 0)
  ?(leave_open = [])
  ?(life_available = 40)
  ?(krrik_active = false)
  ?(delve_cards = [])
  ?(improvise_artifacts = [])
  ?(convoke_creatures = [])
  ()
  =
  let generic_needed = cost.generic + (cost.x_count * Int.max 0 x) in
  let variants = expand_cost_variants cost ~krrik_active in
  List.find_map variants ~f:(fun (required_symbols, base_life_paid) ->
    solve_concrete
      ~pool
      ~sources
      ~required_symbols
      ~generic_needed
      ~leave_open
      ~base_life_paid
      ~life_available
      ~delve_cards
      ~improvise_artifacts
      ~convoke_creatures)
;;

let total_available_mana ~pool ~(sources : Mana_source.t list) =
  let base_mana =
    Mana_pool.total pool
    + List.sum (module Int) sources ~f:(fun (s : Mana_source.t) ->
        List.fold s.modes ~init:0 ~f:(fun acc -> function
          | Produce_choice { amount; _ } -> Int.max acc amount
          | _ -> acc))
  in
  let signet_bonus =
    if base_mana <= 0
    then 0
    else
      List.count sources ~f:(fun (s : Mana_source.t) ->
        List.exists s.modes ~f:(function
          | Produce_pair { activation_generic; _ } -> activation_generic <= 1
          | _ -> false))
  in
  base_mana + signet_bonus
;;

let max_affordable_x
  ~pool
  ~sources
  ~(cost : Cr_mana_cost.t)
  ?(life_available = 40)
  ?(krrik_active = false)
  ()
  =
  if cost.x_count <= 0
  then 0
  else (
    let upper =
      Int.max
        0
        ((total_available_mana ~pool ~sources + (if krrik_active then 6 else 0)) / cost.x_count)
    in
    let rec search x =
      if x <= 0
      then 0
      else (
        match solve_payment ~pool ~sources ~cost ~x ~life_available ~krrik_active () with
        | Some _ -> x
        | None -> search (x - 1))
    in
    search upper)
;;

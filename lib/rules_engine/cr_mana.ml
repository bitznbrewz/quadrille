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

type requirement =
  | Req_symbol of Mana_symbol.t
  | Req_leave_open of Card.Color.t

(** Flatten a source's modes for satisfying a single symbol requirement,
    ordered from cheapest (no sacrifice, no pain, fewest colors) to most expensive. *)
type candidate_choice =
  { source : Mana_source.t
  ; activation : Source_activation.t
  ; extra_generic_needed : int
  ; extra_color_needed : Card.Color.t list option
  ; leftover : Mana_symbol.t list
  ; penalty : int
  }

let mode_candidates_for_symbol (src : Mana_source.t) (sym : Mana_symbol.t) =
  List.concat_map src.modes ~f:(fun mode ->
    match mode with
    | Produce_choice { options; amount; life_cost; self_damage; sacrifice_self; tap_self } ->
      if amount > 0 && List.mem options sym ~equal:Mana_symbol.equal
      then (
        let produced = List.init amount ~f:(fun _ -> sym) in
        let leftover = List.tl_exn produced in
        let penalty =
          (if sacrifice_self then 1000 else 0)
          + ((life_cost + self_damage) * 100)
          + (List.length options * 3)
          + (amount * 2)
        in
        [ { source = src
          ; activation =
              { source_id = src.source_id
              ; produced
              ; life_cost
              ; self_damage
              ; sacrifice_self
              ; tap_self
              }
          ; extra_generic_needed = 0
          ; extra_color_needed = None
          ; leftover
          ; penalty
          }
        ])
      else []
    | Produce_pair { first; second; activation_generic; tap_self } ->
      (match sym with
       | Color c when Card.Color.equal c first ->
         [ { source = src
           ; activation =
               { source_id = src.source_id
               ; produced = [ Color first; Color second ]
               ; life_cost = 0
               ; self_damage = 0
               ; sacrifice_self = false
               ; tap_self
               }
           ; extra_generic_needed = activation_generic
           ; extra_color_needed = None
           ; leftover = [ Color second ]
           ; penalty = 15
           }
         ]
       | Color c when Card.Color.equal c second ->
         [ { source = src
           ; activation =
               { source_id = src.source_id
               ; produced = [ Color first; Color second ]
               ; life_cost = 0
               ; self_damage = 0
               ; sacrifice_self = false
               ; tap_self
               }
           ; extra_generic_needed = activation_generic
           ; extra_color_needed = None
           ; leftover = [ Color first ]
           ; penalty = 15
           }
         ]
       | _ -> [])
    | Filter_pair { color_a; color_b; tap_self } ->
      (match sym with
       | Color c when Card.Color.equal c color_a || Card.Color.equal c color_b ->
         let pair_opts =
           [ [ Mana_symbol.Color c; Mana_symbol.Color c ]
           ; (let other = if Card.Color.equal c color_a then color_b else color_a in
              [ Mana_symbol.Color c; Mana_symbol.Color other ])
           ]
         in
         List.map pair_opts ~f:(fun produced ->
           { source = src
           ; activation =
               { source_id = src.source_id
               ; produced
               ; life_cost = 0
               ; self_damage = 0
               ; sacrifice_self = false
               ; tap_self
               }
           ; extra_generic_needed = 0
           ; extra_color_needed = Some [ color_a; color_b ]
           ; leftover = List.tl_exn produced
           ; penalty = 25
           })
       | _ -> []))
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

let best_generic_mode (src : Mana_source.t) =
  let candidates =
    List.filter_map src.modes ~f:(fun mode ->
      match mode with
      | Produce_choice { options; amount; life_cost; self_damage; sacrifice_self; tap_self } ->
        if amount <= 0 || List.is_empty options
        then None
        else (
          let sym =
            if List.mem options Mana_symbol.Colorless ~equal:Mana_symbol.equal
            then Mana_symbol.Colorless
            else List.hd_exn options
          in
          let penalty =
            (if sacrifice_self then 1000 else 0)
            + ((life_cost + self_damage) * 100)
            + (List.length options * 3)
          in
          let act : Source_activation.t =
            { source_id = src.source_id
            ; produced = List.init amount ~f:(fun _ -> sym)
            ; life_cost
            ; self_damage
            ; sacrifice_self
            ; tap_self
            }
          in
          Some (penalty, amount, act))
      | Produce_pair { first; second; activation_generic; tap_self } ->
        let net = 2 - activation_generic in
        if net > 0
        then
          Some
            ( 20
            , net
            , ({ source_id = src.source_id
               ; produced = [ Color first; Color second ]
               ; life_cost = 0
               ; self_damage = 0
               ; sacrifice_self = false
               ; tap_self
               }
               : Source_activation.t) )
        else None
      | Filter_pair _ -> None)
  in
  List.min_elt candidates ~compare:(fun (p1, a1, _) (p2, a2, _) ->
    match Int.compare p1 p2 with
    | 0 -> Int.descending a1 a2
    | c -> c)
;;

let spend_from_pool_generic (pool : Mana_pool.t) needed =
  let spent = ref [] in
  let rem = ref needed in
  let order =
    [ Mana_symbol.Colorless
    ; Color W
    ; Color U
    ; Color B
    ; Color R
    ; Color G
    ]
  in
  List.iter order ~f:(fun sym ->
    while !rem > 0 && Mana_pool.get pool sym > 0 do
      ignore (Mana_pool.spend pool sym 1 : bool);
      spent := sym :: !spent;
      decr rem
    done);
  !rem, List.rev !spent
;;

(** Exact bipartite backtracking solver for a concrete requirement sequence. *)
let solve_concrete
  ~(pool : Mana_pool.t)
  ~(sources : Mana_source.t list)
  ~(required_symbols : Mana_symbol.t list)
  ~(generic_needed : int)
  ~(leave_open : Card.Color.t list)
  ~(base_life_paid : int)
  ~(life_available : int)
  ~(delve_cards : Ids.Card_instance_id.t list)
  ~(improvise_artifacts : Ids.Card_instance_id.t list)
  ~(convoke_creatures : (Ids.Card_instance_id.t * Card.Color.t list) list)
  : Payment_plan.t option
  =
  if base_life_paid >= life_available && base_life_paid > 0
  then None
  else (
    let pool_copy = Mana_pool.copy pool in
    let pool_spent = ref [] in
    (* 1. Satisfy exact symbols from floating mana pool first *)
    let remaining_syms =
      List.filter required_symbols ~f:(fun sym ->
        if Mana_pool.spend pool_copy sym 1
        then (
          pool_spent := sym :: !pool_spent;
          false)
        else true)
    in
    let reqs =
      List.map leave_open ~f:(fun c -> Req_leave_open c)
      @ List.map remaining_syms ~f:(fun s -> Req_symbol s)
    in
    let search_steps = ref 0 in
    let max_search_steps = 4000 in
    let rec backtrack
      ~(avail : Mana_source.t list)
      ~(used_acts : Source_activation.t list)
      ~(leftover_pool : Mana_symbol.t list)
      ~(extra_generic : int)
      ~(life_so_far : int)
      ~(dmg_so_far : int)
      ~(convoke_avail : (Ids.Card_instance_id.t * Card.Color.t list) list)
      ~(convoke_used : Ids.Card_instance_id.t list)
      reqs
      =
      incr search_steps;
      if !search_steps > max_search_steps
      then None
      else (
        match reqs with
        | [] ->
          (* Finish paying generic_needed + extra_generic *)
          let total_gen = generic_needed + extra_generic in
          let leftover_ref = ref leftover_pool in
          let gen_rem = ref total_gen in
          let colors_from_leftover = ref [] in
          (* Use leftover mana produced by already-tapped sources (e.g., Sol Ring / Signet) *)
          let unused_leftover = ref [] in
          List.iter !leftover_ref ~f:(fun sym ->
            if !gen_rem > 0
            then (
              decr gen_rem;
              match sym with
              | Color c -> colors_from_leftover := c :: !colors_from_leftover
              | Colorless -> ())
            else unused_leftover := sym :: !unused_leftover);
          (* Use remaining floating pool *)
          let pool_gen = Mana_pool.copy pool_copy in
          let rem_after_pool, gen_pool_spent = spend_from_pool_generic pool_gen !gen_rem in
          gen_rem := rem_after_pool;
          (* Use Delve cards if available *)
          let delve_used = List.take delve_cards (Int.max 0 !gen_rem) in
          gen_rem := Int.max 0 (!gen_rem - List.length delve_used);
          (* Use Improvise artifacts (not already tapped as mana sources) *)
          let tapped_ids =
            List.map used_acts ~f:(fun a -> a.source_id)
            |> Ids.Card_instance_id.Set.of_list
          in
          let free_improv =
            List.filter improvise_artifacts ~f:(fun id -> not (Set.mem tapped_ids id))
          in
          let improv_used = List.take free_improv (Int.max 0 !gen_rem) in
          gen_rem := Int.max 0 (!gen_rem - List.length improv_used);
          (* Use remaining Convoke creatures *)
          let free_convoke =
            List.filter convoke_avail ~f:(fun (id, _) -> not (Set.mem tapped_ids id))
            |> List.map ~f:fst
          in
          let extra_convoke = List.take free_convoke (Int.max 0 !gen_rem) in
          gen_rem := Int.max 0 (!gen_rem - List.length extra_convoke);
          (* Use remaining untapped mana sources for generic *)
          let sorted_gen_sources =
            List.filter_map avail ~f:(fun src ->
              Option.map (best_generic_mode src) ~f:(fun (pen, amt, act) ->
                pen, amt, src, act))
            |> List.sort ~compare:(fun (p1, a1, _, _) (p2, a2, _, _) ->
              match Int.compare p1 p2 with
              | 0 -> Int.descending a1 a2
              | c -> c)
          in
          let rec take_generic acts life dmg leftover_acc rem = function
            | _ when rem <= 0 -> Some (acts, life, dmg, leftover_acc)
            | [] -> None
            | (_, amt, _, (act : Source_activation.t)) :: tl ->
              let next_life = life + act.life_cost in
              let next_dmg = dmg + act.self_damage in
              if next_life + next_dmg >= life_available && act.life_cost + act.self_damage > 0
              then take_generic acts life dmg leftover_acc rem tl
              else (
                let excess = Int.max 0 (amt - rem) in
                let extra_syms = List.take act.produced excess in
                take_generic
                  (act :: acts)
                  next_life
                  next_dmg
                  (extra_syms @ leftover_acc)
                  (rem - amt)
                  tl)
          in
          (match
             take_generic
               used_acts
               life_so_far
               dmg_so_far
               !unused_leftover
               !gen_rem
               sorted_gen_sources
           with
           | None -> None
           | Some (all_acts, final_life, final_dmg, final_leftover) ->
             let all_pool_spent = List.rev !pool_spent @ gen_pool_spent in
             let colors_spent =
               let from_pool =
                 List.filter_map all_pool_spent ~f:(function
                   | Color c -> Some c
                   | Colorless -> None)
               in
               let from_acts =
                 List.concat_map all_acts ~f:(fun a ->
                   List.filter_map a.produced ~f:(function
                     | Color c -> Some c
                     | Colorless -> None))
               in
               List.dedup_and_sort (from_pool @ from_acts) ~compare:Card.Color.compare
             in
             let total_mana_spent =
               List.length all_pool_spent
               + List.sum (module Int) all_acts ~f:(fun a -> List.length a.produced)
               - List.length final_leftover
               - extra_generic
             in
             Some
               { Payment_plan.pool_spent = all_pool_spent
               ; activations = List.rev all_acts
               ; delve_exile = delve_used
               ; improvise_tap = improv_used
               ; convoke_tap = List.rev convoke_used @ extra_convoke
               ; life_paid = final_life
               ; self_damage_taken = final_dmg
               ; colors_spent
               ; total_mana_spent = Int.max 0 total_mana_spent
               ; leftover_to_pool = final_leftover
               })
        | Req_leave_open col :: rest ->
          let candidates =
            List.filter avail ~f:(fun s -> can_reserve_color s col)
            |> List.sort ~compare:(fun s1 s2 ->
              Int.compare (Mana_source.max_mana_output s1) (Mana_source.max_mana_output s2))
          in
          List.find_map candidates ~f:(fun chosen ->
            let next_avail =
              List.filter avail ~f:(fun s ->
                not (Ids.Card_instance_id.equal s.source_id chosen.source_id))
            in
            backtrack
              ~avail:next_avail
              ~used_acts
              ~leftover_pool
              ~extra_generic
              ~life_so_far
              ~dmg_so_far
              ~convoke_avail
              ~convoke_used
              rest)
        | Req_symbol sym :: rest ->
          (* First try satisfying from leftover mana already generated by multi-mana sources! *)
          let via_leftover =
            match List.findi leftover_pool ~f:(fun _ s -> Mana_symbol.equal s sym) with
            | Some (idx, _) ->
              let next_leftover =
                List.filteri leftover_pool ~f:(fun i _ -> i <> idx)
              in
              backtrack
                ~avail
                ~used_acts
                ~leftover_pool:next_leftover
                ~extra_generic
                ~life_so_far
                ~dmg_so_far
                ~convoke_avail
                ~convoke_used
                rest
            | None -> None
          in
          (match via_leftover with
           | Some _ as ok -> ok
           | None ->
             (* Try Convoke creature matching this color *)
             let via_convoke =
               match sym with
               | Color col ->
                 List.find_map convoke_avail ~f:(fun (cid, cols) ->
                   if List.mem cols col ~equal:Card.Color.equal
                   then (
                     let next_conv =
                       List.filter convoke_avail ~f:(fun (id, _) ->
                         not (Ids.Card_instance_id.equal id cid))
                     in
                     backtrack
                       ~avail
                       ~used_acts
                       ~leftover_pool
                       ~extra_generic
                       ~life_so_far
                       ~dmg_so_far
                       ~convoke_avail:next_conv
                       ~convoke_used:(cid :: convoke_used)
                       rest)
                   else None)
               | Colorless -> None
             in
             (match via_convoke with
              | Some _ as ok -> ok
              | None ->
                (* Try untapped mana sources, ordered by lowest penalty *)
                let candidates =
                  List.concat_map avail ~f:(fun s -> mode_candidates_for_symbol s sym)
                  |> List.sort ~compare:(fun c1 c2 -> Int.compare c1.penalty c2.penalty)
                in
                List.find_map candidates ~f:(fun cand ->
                  let next_life = life_so_far + cand.activation.life_cost in
                  let next_dmg = dmg_so_far + cand.activation.self_damage in
                  if (cand.activation.life_cost > 0 || cand.activation.self_damage > 0)
                     && next_life + next_dmg >= life_available
                  then None
                  else (
                    let next_avail =
                      List.filter avail ~f:(fun s ->
                        not
                          (Ids.Card_instance_id.equal s.source_id cand.source.source_id))
                    in
                    match cand.extra_color_needed with
                    | None ->
                      backtrack
                        ~avail:next_avail
                        ~used_acts:(cand.activation :: used_acts)
                        ~leftover_pool:(cand.leftover @ leftover_pool)
                        ~extra_generic:(extra_generic + cand.extra_generic_needed)
                        ~life_so_far:next_life
                        ~dmg_so_far:next_dmg
                        ~convoke_avail
                        ~convoke_used
                        rest
                    | Some filter_cols ->
                      (* Filter land requires spending one of filter_cols to activate *)
                      List.find_map filter_cols ~f:(fun fc ->
                        backtrack
                          ~avail:next_avail
                          ~used_acts:(cand.activation :: used_acts)
                          ~leftover_pool:(cand.leftover @ leftover_pool)
                          ~extra_generic:(extra_generic + cand.extra_generic_needed)
                          ~life_so_far:next_life
                          ~dmg_so_far:next_dmg
                          ~convoke_avail
                          ~convoke_used
                          (Req_symbol (Color fc) :: rest)))))))
    in
    backtrack
      ~avail:sources
      ~used_acts:[]
      ~leftover_pool:[]
      ~extra_generic:0
      ~life_so_far:base_life_paid
      ~dmg_so_far:0
      ~convoke_avail:convoke_creatures
      ~convoke_used:[]
      reqs)
;;

(** Expand hybrid, Phyrexian, and K'rrik alternatives into concrete (symbols, life_paid)
    variants, preferring mana payment over life payment unless mana is unavailable. *)
let expand_cost_variants (cost : Cr_mana_cost.t) ~krrik_active =
  let base_syms =
    List.init cost.colorless ~f:(fun _ -> Mana_symbol.Colorless)
    @ List.map cost.colored ~f:(fun c -> Mana_symbol.Color c)
  in
  (* Expand K'rrik optional {B} -> 2 life *)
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
      (* Try paying as many {B} with mana as possible first, then progressively substitute 2 life *)
      List.init (num_b + 1) ~f:(fun life_subs ->
        let mana_b = List.init (num_b - life_subs) ~f:(fun _ -> Mana_symbol.Color B) in
        non_b @ mana_b, life_subs * 2))
  in
  (* Expand Phyrexian pips (prefer mana first, then 2 life) *)
  let after_phyrexian =
    List.fold cost.phyrexian ~init:after_krrik ~f:(fun acc col ->
      List.concat_map acc ~f:(fun (syms, life) ->
        [ Mana_symbol.Color col :: syms, life; syms, life + 2 ]))
  in
  (* Expand Hybrid pips *)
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

let total_available_mana ~pool ~sources =
  Mana_pool.total pool
  + List.sum (module Int) sources ~f:Mana_source.max_mana_output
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
      Int.max 0 ((total_available_mana ~pool ~sources + (if krrik_active then 6 else 0)) / cost.x_count)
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

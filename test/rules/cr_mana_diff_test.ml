open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
module Core_color = Quadrille_core.Color
module Core_mana = Quadrille_core.Mana

(* ========================================================================= *)
(* Generators & Shrinkers *)
(* ========================================================================= *)

let gen_core_color : Core_color.t Quickcheck.Generator.t =
  Quickcheck.Generator.of_list Core_color.all
;;

let gen_proto_color : Card.Color.t Quickcheck.Generator.t =
  Quickcheck.Generator.of_list Card.Color.all
;;

let gen_distinct_core_color_pair : (Core_color.t * Core_color.t) Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%bind a = gen_core_color in
  let others = List.filter Core_color.all ~f:(fun c -> not (Core_color.equal c a)) in
  let%map b = Quickcheck.Generator.of_list others in
  a, b
;;

let gen_distinct_proto_color_pair : (Card.Color.t * Card.Color.t) Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%map a, b = gen_distinct_core_color_pair in
  Card.Color.of_core a, Card.Color.of_core b
;;

let gen_special_pip_shared : Core_mana.Special_pip.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  Quickcheck.Generator.weighted_union
    [ ( 1.0
      , let%map a, b = gen_distinct_core_color_pair in
        Core_mana.Special_pip.Hybrid (a, b) )
    ; ( 1.0
      , let%map c = gen_core_color in
        Core_mana.Special_pip.Colorless_hybrid c )
    ; ( 1.0
      , let%map c = gen_core_color in
        Core_mana.Special_pip.Phyrexian c )
    ]
;;

let gen_special_pip_any : Core_mana.Special_pip.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  Quickcheck.Generator.weighted_union
    [ ( 2.0
      , let%map a, b = gen_distinct_core_color_pair in
        Core_mana.Special_pip.Hybrid (a, b) )
    ; ( 1.0
      , let%map c = gen_core_color in
        Core_mana.Special_pip.Two_brid c )
    ; ( 1.0
      , let%map c = gen_core_color in
        Core_mana.Special_pip.Colorless_hybrid c )
    ; ( 2.0
      , let%map c = gen_core_color in
        Core_mana.Special_pip.Phyrexian c )
    ; ( 1.0
      , let%map a, b = gen_distinct_core_color_pair in
        Core_mana.Special_pip.Hybrid_phyrexian (a, b) )
    ]
;;

let gen_plain_core_cost : Core_mana.Cost.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%bind generic = Int.gen_incl 0 6 in
  let%bind white = Int.gen_incl 0 3 in
  let%bind blue = Int.gen_incl 0 3 in
  let%bind black = Int.gen_incl 0 3 in
  let%bind red = Int.gen_incl 0 3 in
  let%map green = Int.gen_incl 0 3 in
  Core_mana.Cost.make ~generic ~white ~blue ~black ~red ~green ()
;;

let gen_full_core_cost : Core_mana.Cost.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%bind generic = Int.gen_incl 0 5 in
  let%bind white = Int.gen_incl 0 2 in
  let%bind blue = Int.gen_incl 0 2 in
  let%bind black = Int.gen_incl 0 2 in
  let%bind red = Int.gen_incl 0 2 in
  let%bind green = Int.gen_incl 0 2 in
  let%bind colorless = Int.gen_incl 0 2 in
  let%bind snow = Int.gen_incl 0 2 in
  let%bind x_count = Int.gen_incl 0 2 in
  let%bind n_special = Int.gen_incl 0 4 in
  let%map special_pips =
    Quickcheck.Generator.list_with_length n_special gen_special_pip_any
  in
  Core_mana.Cost.make
    ~generic
    ~white
    ~blue
    ~black
    ~red
    ~green
    ~colorless
    ~snow
    ~x_count
    ~special_pips
    ()
;;

let gen_shared_core_cost : Core_mana.Cost.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%bind generic = Int.gen_incl 0 5 in
  let%bind white = Int.gen_incl 0 2 in
  let%bind blue = Int.gen_incl 0 2 in
  let%bind black = Int.gen_incl 0 2 in
  let%bind red = Int.gen_incl 0 2 in
  let%bind green = Int.gen_incl 0 2 in
  let%bind colorless = Int.gen_incl 0 2 in
  let%bind x_count = Int.gen_incl 0 2 in
  let%bind n_special = Int.gen_incl 0 4 in
  let%map special_pips =
    Quickcheck.Generator.list_with_length n_special gen_special_pip_shared
  in
  Core_mana.Cost.make
    ~generic
    ~white
    ~blue
    ~black
    ~red
    ~green
    ~colorless
    ~x_count
    ~special_pips
    ()
;;

let gen_proto_mana_cost : Card.Mana_cost.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%bind generic = Int.gen_incl 0 6 in
  let%bind n_colored = Int.gen_incl 0 6 in
  let%map colored = Quickcheck.Generator.list_with_length n_colored gen_proto_color in
  { Card.Mana_cost.generic; colored }
;;

let gen_cr_mana_cost : Cr_mana_cost.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%bind generic = Int.gen_incl 0 5 in
  let%bind n_colored = Int.gen_incl 0 5 in
  let%bind colored = Quickcheck.Generator.list_with_length n_colored gen_proto_color in
  let%bind colorless = Int.gen_incl 0 2 in
  let%bind n_phy = Int.gen_incl 0 3 in
  let%bind phyrexian = Quickcheck.Generator.list_with_length n_phy gen_proto_color in
  let%bind n_ch = Int.gen_incl 0 2 in
  let%bind colorless_hybrid = Quickcheck.Generator.list_with_length n_ch gen_proto_color in
  let%bind n_hyb = Int.gen_incl 0 3 in
  let%bind hybrid =
    Quickcheck.Generator.list_with_length n_hyb gen_distinct_proto_color_pair
  in
  let%map x_count = Int.gen_incl 0 2 in
  { Cr_mana_cost.generic; colored; colorless; phyrexian; hybrid; colorless_hybrid; x_count }
;;

let shrink_nonneg n =
  if n <= 0
  then Sequence.empty
  else Sequence.of_list (List.dedup_and_sort [ 0; n / 2; n - 1 ] ~compare:Int.compare)
;;

let shrink_list xs =
  let rec drop_each prefix = function
    | [] -> []
    | x :: rest -> List.rev_append prefix rest :: drop_each (x :: prefix) rest
  in
  Sequence.of_list (drop_each [] xs)
;;

let shrink_cr_mana_cost : Cr_mana_cost.t Quickcheck.Shrinker.t =
  Quickcheck.Shrinker.create (fun (c : Cr_mana_cost.t) ->
    Sequence.concat
      (Sequence.of_list
         [ Sequence.map (shrink_nonneg c.generic) ~f:(fun generic -> { c with generic })
         ; Sequence.map (shrink_nonneg c.colorless) ~f:(fun colorless ->
             { c with colorless })
         ; Sequence.map (shrink_nonneg c.x_count) ~f:(fun x_count -> { c with x_count })
         ; Sequence.map (shrink_list c.colored) ~f:(fun colored -> { c with colored })
         ; Sequence.map (shrink_list c.phyrexian) ~f:(fun phyrexian ->
             { c with phyrexian })
         ; Sequence.map (shrink_list c.colorless_hybrid) ~f:(fun colorless_hybrid -> { c with colorless_hybrid })
         ; Sequence.map (shrink_list c.hybrid) ~f:(fun hybrid -> { c with hybrid })
         ]))
;;

let shrink_core_cost : Core_mana.Cost.t Quickcheck.Shrinker.t =
  Quickcheck.Shrinker.create (fun (c : Core_mana.Cost.t) ->
    Sequence.concat
      (Sequence.of_list
         [ Sequence.map (shrink_nonneg c.generic) ~f:(fun generic -> { c with generic })
         ; Sequence.map (shrink_nonneg c.white) ~f:(fun white -> { c with white })
         ; Sequence.map (shrink_nonneg c.blue) ~f:(fun blue -> { c with blue })
         ; Sequence.map (shrink_nonneg c.black) ~f:(fun black -> { c with black })
         ; Sequence.map (shrink_nonneg c.red) ~f:(fun red -> { c with red })
         ; Sequence.map (shrink_nonneg c.green) ~f:(fun green -> { c with green })
         ; Sequence.map (shrink_nonneg c.colorless) ~f:(fun colorless ->
             { c with colorless })
         ; Sequence.map (shrink_nonneg c.snow) ~f:(fun snow -> { c with snow })
         ; Sequence.map (shrink_nonneg c.x_count) ~f:(fun x_count -> { c with x_count })
         ; Sequence.map (shrink_list c.special_pips) ~f:(fun special_pips ->
             { c with special_pips })
         ]))
;;

(* ========================================================================= *)
(* Shared-Domain Differential Test Case & Shrinker *)
(* ========================================================================= *)

module Single_source = struct
  type t =
    | Fixed_color of Core_color.t
    | Colorless_rock
    | Choice_colors of Core_color.t list
    | Any_color
  [@@deriving sexp, compare, equal]

  let gen : t Quickcheck.Generator.t =
    let open Quickcheck.Generator.Let_syntax in
    Quickcheck.Generator.weighted_union
      [ ( 2.0
        , let%map c = gen_core_color in
          Fixed_color c )
      ; 1.5, return Colorless_rock
      ; ( 3.0
        , let%bind k = Int.gen_incl 2 4 in
          let%map cols = Quickcheck.Generator.list_with_length k gen_core_color in
          let unique = List.dedup_and_sort cols ~compare:Core_color.compare in
          match unique with
          | [] -> Colorless_rock
          | [ c ] -> Fixed_color c
          | cs when List.length cs = 5 -> Any_color
          | cs -> Choice_colors cs )
      ; 2.0, return Any_color
      ]
  ;;

  let to_core_production = function
    | Fixed_color c -> Core_mana.Production.Fixed c
    | Colorless_rock -> Core_mana.Production.Colorless
    | Choice_colors cs -> Core_mana.Production.Choice cs
    | Any_color -> Core_mana.Production.Any_color
  ;;

  let to_cr_source ~id = function
    | Fixed_color c ->
      Cr_mana.Mana_source.simple_land id ~name:"Basic" [ Card.Color.of_core c ]
    | Colorless_rock ->
      Cr_mana.Mana_source.colorless_source id ~name:"Colorless_rock" ~amount:1 ()
    | Choice_colors cs ->
      Cr_mana.Mana_source.simple_land
        id
        ~name:"Choice_land"
        (List.map cs ~f:Card.Color.of_core)
    | Any_color -> Cr_mana.Mana_source.simple_land id ~name:"Any_land" Card.Color.all
  ;;
end

module Diff_case = struct
  type t =
    { pool_w : int
    ; pool_u : int
    ; pool_b : int
    ; pool_r : int
    ; pool_g : int
    ; pool_c : int
    ; sources : Single_source.t list
    ; cost : Cr_mana_cost.t
    ; x : int
    ; life_budget : int
    }
  [@@deriving sexp, compare, equal]

  let gen ?(require_x = false) () : t Quickcheck.Generator.t =
    let open Quickcheck.Generator.Let_syntax in
    let%bind pool_w = Int.gen_incl 0 3 in
    let%bind pool_u = Int.gen_incl 0 3 in
    let%bind pool_b = Int.gen_incl 0 3 in
    let%bind pool_r = Int.gen_incl 0 3 in
    let%bind pool_g = Int.gen_incl 0 3 in
    let%bind pool_c = Int.gen_incl 0 2 in
    let%bind n_sources = Int.gen_incl 0 6 in
    let%bind sources =
      Quickcheck.Generator.list_with_length n_sources Single_source.gen
    in
    let%bind base_cost = gen_cr_mana_cost in
    let%bind cost =
      if require_x && base_cost.x_count = 0
      then (
        let%map x_count = Int.gen_incl 1 2 in
        { base_cost with x_count })
      else return base_cost
    in
    let%bind x = if cost.x_count > 0 then Int.gen_incl 0 4 else Int.gen_incl 0 2 in
    let%map life_budget = Int.gen_incl 0 10 in
    { pool_w; pool_u; pool_b; pool_r; pool_g; pool_c; sources; cost; x; life_budget }
  ;;

  let shrinker : t Quickcheck.Shrinker.t =
    Quickcheck.Shrinker.create (fun tc ->
      Sequence.concat
        (Sequence.of_list
           [ Sequence.map (shrink_nonneg tc.pool_w) ~f:(fun pool_w -> { tc with pool_w })
           ; Sequence.map (shrink_nonneg tc.pool_u) ~f:(fun pool_u -> { tc with pool_u })
           ; Sequence.map (shrink_nonneg tc.pool_b) ~f:(fun pool_b -> { tc with pool_b })
           ; Sequence.map (shrink_nonneg tc.pool_r) ~f:(fun pool_r -> { tc with pool_r })
           ; Sequence.map (shrink_nonneg tc.pool_g) ~f:(fun pool_g -> { tc with pool_g })
           ; Sequence.map (shrink_nonneg tc.pool_c) ~f:(fun pool_c -> { tc with pool_c })
           ; Sequence.map (shrink_list tc.sources) ~f:(fun sources -> { tc with sources })
           ; Sequence.map
               (Quickcheck.Shrinker.shrink shrink_cr_mana_cost tc.cost)
               ~f:(fun cost -> { tc with cost })
           ; Sequence.map (shrink_nonneg tc.x) ~f:(fun x -> { tc with x })
           ; Sequence.map (shrink_nonneg tc.life_budget) ~f:(fun life_budget ->
               { tc with life_budget })
           ]))
  ;;

  let to_core_pool tc : Core_mana.Pool.t =
    let pool =
      Core_mana.Pool.empty
      |> Core_mana.Pool.add ~amount:tc.pool_w (Fixed White)
      |> Core_mana.Pool.add ~amount:tc.pool_u (Fixed Blue)
      |> Core_mana.Pool.add ~amount:tc.pool_b (Fixed Black)
      |> Core_mana.Pool.add ~amount:tc.pool_r (Fixed Red)
      |> Core_mana.Pool.add ~amount:tc.pool_g (Fixed Green)
      |> Core_mana.Pool.add ~amount:tc.pool_c Colorless
    in
    List.fold tc.sources ~init:pool ~f:(fun acc src ->
      Core_mana.Pool.add (Single_source.to_core_production src) acc)
  ;;

  let to_cr_supply tc : Mana_pool.t * Cr_mana.Mana_source.t list =
    let pool = Mana_pool.empty () in
    Mana_pool.add pool (Color W) tc.pool_w;
    Mana_pool.add pool (Color U) tc.pool_u;
    Mana_pool.add pool (Color B) tc.pool_b;
    Mana_pool.add pool (Color R) tc.pool_r;
    Mana_pool.add pool (Color G) tc.pool_g;
    Mana_pool.add pool Colorless tc.pool_c;
    let sources =
      List.mapi tc.sources ~f:(fun idx src ->
        Single_source.to_cr_source ~id:(Ids.Card_instance_id.of_int (idx + 1)) src)
    in
    pool, sources
  ;;
end

let cr_cost_colors (c : Cr_mana_cost.t) : Card.Color.t list =
  let hybrid_colors = List.concat_map c.hybrid ~f:(fun (a, b) -> [ a; b ]) in
  List.dedup_and_sort
    (c.colored @ c.phyrexian @ c.colorless_hybrid @ hybrid_colors)
    ~compare:Card.Color.compare
;;

let canonicalize_proto_cost (c : Card.Mana_cost.t) : Card.Mana_cost.t =
  { generic = Int.max 0 c.generic
  ; colored = List.sort c.colored ~compare:Card.Color.compare
  }
;;

let canonicalize_cr_cost (c : Cr_mana_cost.t) : Cr_mana_cost.t =
  { generic = Int.max 0 c.generic
  ; colored = List.sort c.colored ~compare:Card.Color.compare
  ; colorless = Int.max 0 c.colorless
  ; phyrexian = c.phyrexian
  ; hybrid = c.hybrid
  ; colorless_hybrid = c.colorless_hybrid
  ; x_count = Int.max 0 c.x_count
  }
;;

let canonicalize_shared_core_cost (c : Core_mana.Cost.t) : Core_mana.Cost.t =
  let hybrids, phyrexians =
    List.partition_tf c.special_pips ~f:(function
      | Hybrid _ -> true
      | _ -> false)
  in
  let colorless_hybrids, phyrexians =
    List.partition_tf phyrexians ~f:(function
      | Colorless_hybrid _ -> true
      | Hybrid _ | Two_brid _ | Phyrexian _ | Hybrid_phyrexian _ -> false)
  in
  { c with special_pips = hybrids @ colorless_hybrids @ phyrexians }
;;

let assert_diff_case (tc : Diff_case.t) =
  let core_pool = Diff_case.to_core_pool tc in
  let core_cost = Cr_mana_cost.to_core tc.cost in
  let cr_pool, cr_sources = Diff_case.to_cr_supply tc in
  let total_in = Core_mana.Pool.total core_pool in
  let cr_total_in = Mana_pool.total cr_pool + List.length cr_sources in
  if total_in <> cr_total_in
  then
    raise_s
      [%message
        "Supply total mismatch between Core and Cr_mana"
          (total_in : int)
          (cr_total_in : int)
          (tc : Diff_case.t)];
  let core_res =
    Core_mana.Pool.pay_detailed ~x:tc.x ~life_budget:tc.life_budget core_pool core_cost
  in
  let core_can =
    Core_mana.Pool.can_pay ~x:tc.x ~life_budget:tc.life_budget core_pool core_cost
  in
  let cr_res =
    Cr_mana.solve_payment
      ~pool:cr_pool
      ~sources:cr_sources
      ~cost:tc.cost
      ~x:tc.x
      ~life_available:tc.life_budget
      ()
  in
  if not (Bool.equal core_can (Option.is_some core_res))
  then
    raise_s
      [%message
        "Core.Mana.Pool.can_pay disagreed with pay_detailed"
          (core_can : bool)
          (core_res : Core_mana.Pool.Payment_result.t option)
          (tc : Diff_case.t)];
  if not (Bool.equal (Option.is_some core_res) (Option.is_some cr_res))
  then
    raise_s
      [%message
        "Payability mismatch between Core.Mana.Pool and Cr_mana.solve_payment"
          (core_res : Core_mana.Pool.Payment_result.t option)
          (cr_res : Cr_mana.Payment_plan.t option)
          (core_pool : Core_mana.Pool.t)
          (core_cost : Core_mana.Cost.t)
          (tc : Diff_case.t)];
  (match core_res, cr_res with
   | None, None -> ()
   | Some core_pay, Some cr_plan ->
     if core_pay.life_paid <> cr_plan.life_paid
     then
       raise_s
         [%message
           "Minimum life_paid mismatch between Core.Mana.Pool and Cr_mana"
             ~core_life_paid:(core_pay.life_paid : int)
             ~cr_life_paid:(cr_plan.life_paid : int)
             (core_pay : Core_mana.Pool.Payment_result.t)
             (cr_plan : Cr_mana.Payment_plan.t)
             (tc : Diff_case.t)];
     if core_pay.life_paid > tc.life_budget || core_pay.life_paid mod 2 <> 0
     then
       raise_s
         [%message
           "Invalid life_paid value"
             ~life_paid:(core_pay.life_paid : int)
             ~life_budget:(tc.life_budget : int)
             (tc : Diff_case.t)];
     let core_spent = total_in - Core_mana.Pool.total core_pay.remaining in
     let cr_remaining =
       Mana_pool.total cr_pool
       - List.length cr_plan.pool_spent
       + (List.length cr_sources - List.length cr_plan.activations)
       + List.length cr_plan.leftover_to_pool
     in
     let cr_spent_conserved = cr_total_in - cr_remaining in
     let expected_spent =
       Cr_mana_cost.mana_value ~x:tc.x tc.cost - (core_pay.life_paid / 2)
     in
     if core_spent <> cr_plan.total_mana_spent
        || cr_spent_conserved <> cr_plan.total_mana_spent
        || core_spent <> expected_spent
     then
       raise_s
         [%message
           "Mana conservation mismatch"
             (total_in : int)
             (core_spent : int)
             ~cr_plan_total_mana_spent:(cr_plan.total_mana_spent : int)
             (cr_spent_conserved : int)
             (expected_spent : int)
             (core_pay : Core_mana.Pool.Payment_result.t)
             (cr_plan : Cr_mana.Payment_plan.t)
             (tc : Diff_case.t)];
     if (not (List.is_empty cr_plan.leftover_to_pool)) || cr_plan.self_damage_taken <> 0
     then
       raise_s
         [%message
           "Unexpected leftover or self_damage for single-mana 0-cost sources"
             (cr_plan : Cr_mana.Payment_plan.t)
             (tc : Diff_case.t)]
   | _ -> assert false);
  let core_max_x = Core_mana.Pool.max_x ~life_budget:tc.life_budget core_pool core_cost in
  let cr_max_x =
    Cr_mana.max_affordable_x
      ~pool:cr_pool
      ~sources:cr_sources
      ~cost:tc.cost
      ~life_available:tc.life_budget
      ()
  in
  let cr_can_zero =
    Option.is_some
      (Cr_mana.solve_payment
         ~pool:cr_pool
         ~sources:cr_sources
         ~cost:tc.cost
         ~x:0
         ~life_available:tc.life_budget
         ())
  in
  match core_max_x with
  | None ->
    if cr_can_zero || cr_max_x <> 0
    then
      raise_s
        [%message
          "max_x mismatch on unpayable cost"
            (core_max_x : int option)
            (cr_max_x : int)
            (cr_can_zero : bool)
            (tc : Diff_case.t)]
  | Some k ->
    if (not cr_can_zero) || cr_max_x <> k
    then
      raise_s
        [%message
          "max_x mismatch between Core.Mana.Pool.max_x and Cr_mana.max_affordable_x"
            (core_max_x : int option)
            (cr_max_x : int)
            (cr_can_zero : bool)
            (tc : Diff_case.t)]
;;

(* ========================================================================= *)
(* Property 1: Canonical Conversion Round-Trips & Invariants *)
(* ========================================================================= *)

let%expect_test "canonical color and mana cost conversions round-trip with cmc/colors \
                 preserved"
  =
  (* Exhaustive 5-color bijection *)
  List.iter Core_color.all ~f:(fun c ->
    let proto = Card.Color.of_core c in
    assert (Core_color.equal c (Card.Color.to_core proto));
    assert (String.equal (Core_color.to_symbol c) (Card.Color.to_symbol proto)));
  List.iter Card.Color.all ~f:(fun c ->
    let core = Card.Color.to_core c in
    assert (Card.Color.equal c (Card.Color.of_core core));
    assert (Card.Color.equal c (Card.Color.t_of_sexp (Card.Color.sexp_of_t c)));
    assert (Card.Color.equal c (Card.Color.t_of_yojson (Card.Color.yojson_of_t c)));
    let buf = Bin_prot.Common.create_buf (Card.Color.bin_size_t c) in
    let written = Card.Color.bin_write_t buf ~pos:0 c in
    let pos_ref = ref 0 in
    let decoded = Card.Color.bin_read_t buf ~pos_ref in
    assert (Int.equal written !pos_ref);
    assert (Card.Color.equal c decoded));
  (* Card.Mana_cost <-> Core.Mana.Cost exact bijection on plain costs *)
  Quickcheck.test
    ~seed:(`Deterministic "card-mana-cost-proto-roundtrip-v1")
    ~trials:250
    gen_proto_mana_cost
    ~sexp_of:[%sexp_of: Card.Mana_cost.t]
    ~f:(fun mc ->
      let core = Card.Mana_cost.to_core mc in
      let back = Card.Mana_cost.of_core core in
      assert (Card.Mana_cost.equal (canonicalize_proto_cost mc) back);
      assert (Int.equal (Card.Mana_cost.mana_value mc) (Core_mana.Cost.cmc core));
      assert (
        Int.equal (Card.Mana_cost.mana_value mc) (Core_mana.Cost.mana_value ~x:0 core));
      let proto_colors = List.dedup_and_sort mc.colored ~compare:Card.Color.compare in
      let core_colors = Core_mana.Cost.colors core |> List.map ~f:Card.Color.of_core in
      assert (List.equal Card.Color.equal proto_colors core_colors);
      (* Wire formats remain intact *)
      let sexp_rt = Card.Mana_cost.t_of_sexp (Card.Mana_cost.sexp_of_t mc) in
      let json_rt = Card.Mana_cost.t_of_yojson (Card.Mana_cost.yojson_of_t mc) in
      let bin_rt =
        let buf = Bin_prot.Common.create_buf (Card.Mana_cost.bin_size_t mc) in
        let written = Card.Mana_cost.bin_write_t buf ~pos:0 mc in
        let pos_ref = ref 0 in
        let decoded = Card.Mana_cost.bin_read_t buf ~pos_ref in
        assert (Int.equal written !pos_ref);
        decoded
      in
      assert (Card.Mana_cost.equal mc sexp_rt);
      assert (Card.Mana_cost.equal mc json_rt);
      assert (Card.Mana_cost.equal mc bin_rt));
  Quickcheck.test
    ~seed:(`Deterministic "card-mana-cost-core-plain-roundtrip-v1")
    ~trials:250
    ~shrinker:shrink_core_cost
    gen_plain_core_cost
    ~sexp_of:[%sexp_of: Core_mana.Cost.t]
    ~f:(fun c ->
      let proto = Card.Mana_cost.of_core c in
      let back = Card.Mana_cost.to_core proto in
      assert (Core_mana.Cost.equal c back);
      assert (Int.equal (Core_mana.Cost.cmc c) (Card.Mana_cost.mana_value proto));
      let proto_colors = List.dedup_and_sort proto.colored ~compare:Card.Color.compare in
      assert (
        List.equal
          Core_color.equal
          (Core_mana.Cost.colors c)
          (List.map proto_colors ~f:Card.Color.to_core)));
  (* Card.Mana_cost.of_core preserves CMC on all rich Core costs *)
  Quickcheck.test
    ~seed:(`Deterministic "card-mana-cost-core-rich-cmc-v1")
    ~trials:250
    ~shrinker:shrink_core_cost
    gen_full_core_cost
    ~sexp_of:[%sexp_of: Core_mana.Cost.t]
    ~f:(fun c ->
      let proto = Card.Mana_cost.of_core c in
      assert (Int.equal (Core_mana.Cost.cmc c) (Card.Mana_cost.mana_value proto)));
  (* Cr_mana_cost <-> Core.Mana.Cost exact bijection across generic, WUBRG, C, hybrid,
     Phyrexian, X *)
  Quickcheck.test
    ~seed:(`Deterministic "cr-mana-cost-to-core-roundtrip-v1")
    ~trials:300
    ~shrinker:shrink_cr_mana_cost
    gen_cr_mana_cost
    ~sexp_of:[%sexp_of: Cr_mana_cost.t]
    ~f:(fun cr ->
      let core = Cr_mana_cost.to_core cr in
      let back = Cr_mana_cost.of_core core in
      assert (Cr_mana_cost.equal (canonicalize_cr_cost cr) back);
      assert (Int.equal (Cr_mana_cost.mana_value ~x:0 cr) (Core_mana.Cost.cmc core));
      List.iter [ 0; 1; 3 ] ~f:(fun x ->
        assert (
          Int.equal (Cr_mana_cost.mana_value ~x cr) (Core_mana.Cost.mana_value ~x core)));
      assert (
        List.equal
          Card.Color.equal
          (cr_cost_colors cr)
          (Core_mana.Cost.colors core |> List.map ~f:Card.Color.of_core)));
  Quickcheck.test
    ~seed:(`Deterministic "cr-mana-cost-of-core-roundtrip-v1")
    ~trials:300
    ~shrinker:shrink_core_cost
    gen_shared_core_cost
    ~sexp_of:[%sexp_of: Core_mana.Cost.t]
    ~f:(fun c ->
      let cr = Cr_mana_cost.of_core c in
      let back = Cr_mana_cost.to_core cr in
      assert (Core_mana.Cost.equal (canonicalize_shared_core_cost c) back);
      assert (Int.equal (Core_mana.Cost.cmc c) (Cr_mana_cost.mana_value ~x:0 cr));
      List.iter [ 0; 1; 4 ] ~f:(fun x ->
        assert (Int.equal (Core_mana.Cost.mana_value ~x c) (Cr_mana_cost.mana_value ~x cr)));
      assert (
        List.equal
          Core_color.equal
          (Core_mana.Cost.colors c)
          (List.map (cr_cost_colors cr) ~f:Card.Color.to_core)));
  (* Cr_mana_cost.of_core preserves mana_value on full Core costs (including
     snow/twobrid/etc.) *)
  Quickcheck.test
    ~seed:(`Deterministic "cr-mana-cost-rich-mv-v1")
    ~trials:250
    ~shrinker:shrink_core_cost
    gen_full_core_cost
    ~sexp_of:[%sexp_of: Core_mana.Cost.t]
    ~f:(fun c ->
      let cr = Cr_mana_cost.of_core c in
      List.iter [ 0; 2 ] ~f:(fun x ->
        assert (Int.equal (Core_mana.Cost.mana_value ~x c) (Cr_mana_cost.mana_value ~x cr))));
  print_endline "roundtrip_ok";
  [%expect {| roundtrip_ok |}]
;;

(* ========================================================================= *)
(* Property 2: Core.Mana.Pool <-> Cr_mana Cross-Solver Differential Tests *)
(* ========================================================================= *)

let%expect_test "cross-solver differential: Core.Mana.Pool vs Cr_mana across 600 cases" =
  Quickcheck.test
    ~seed:(`Deterministic "core-vs-cr-mana-diff-v1")
    ~trials:600
    ~shrinker:Diff_case.shrinker
    (Diff_case.gen ~require_x:false ())
    ~sexp_of:[%sexp_of: Diff_case.t]
    ~f:assert_diff_case;
  print_endline "diff_600_ok";
  [%expect {| diff_600_ok |}]
;;

let%expect_test "cross-solver differential: X-cost max_x focus across 250 cases" =
  Quickcheck.test
    ~seed:(`Deterministic "core-vs-cr-mana-diff-x-v1")
    ~trials:250
    ~shrinker:Diff_case.shrinker
    (Diff_case.gen ~require_x:true ())
    ~sexp_of:[%sexp_of: Diff_case.t]
    ~f:(fun tc ->
      assert_diff_case tc;
      let core_pool = Diff_case.to_core_pool tc in
      let core_cost = Cr_mana_cost.to_core tc.cost in
      let cr_pool, cr_sources = Diff_case.to_cr_supply tc in
      match Core_mana.Pool.max_x ~life_budget:tc.life_budget core_pool core_cost with
      | None -> ()
      | Some k ->
        assert (
          Option.is_some
            (Cr_mana.solve_payment
               ~pool:cr_pool
               ~sources:cr_sources
               ~cost:tc.cost
               ~x:k
               ~life_available:tc.life_budget
               ()));
        assert (
          Option.is_none
            (Cr_mana.solve_payment
               ~pool:cr_pool
               ~sources:cr_sources
               ~cost:tc.cost
               ~x:(k + 1)
               ~life_available:tc.life_budget
               ())));
  print_endline "diff_x_250_ok";
  [%expect {| diff_x_250_ok |}]
;;

let gen_tight_adversarial_case : Diff_case.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%bind pool_w = Int.gen_incl 0 1 in
  let%bind pool_u = Int.gen_incl 0 1 in
  let%bind pool_b = Int.gen_incl 0 1 in
  let%bind pool_r = Int.gen_incl 0 1 in
  let%bind pool_g = Int.gen_incl 0 1 in
  let%bind pool_c = Int.gen_incl 0 1 in
  let%bind n_sources = Int.gen_incl 0 5 in
  let%bind sources = Quickcheck.Generator.list_with_length n_sources Single_source.gen in
  let%bind generic = Int.gen_incl 0 3 in
  let%bind n_colored = Int.gen_incl 0 3 in
  let%bind colored = Quickcheck.Generator.list_with_length n_colored gen_proto_color in
  let%bind colorless = Int.gen_incl 0 2 in
  let%bind n_phy = Int.gen_incl 0 3 in
  let%bind phyrexian = Quickcheck.Generator.list_with_length n_phy gen_proto_color in
  let%bind n_ch = Int.gen_incl 0 2 in
  let%bind colorless_hybrid = Quickcheck.Generator.list_with_length n_ch gen_proto_color in
  let%bind n_hyb = Int.gen_incl 0 3 in
  let%bind hybrid =
    Quickcheck.Generator.list_with_length n_hyb gen_distinct_proto_color_pair
  in
  let%bind x_count = Int.gen_incl 0 2 in
  let cost = { Cr_mana_cost.generic; colored; colorless; phyrexian; hybrid; colorless_hybrid; x_count } in
  let%bind x = if x_count > 0 then Int.gen_incl 0 2 else return 0 in
  let%map life_budget = Int.gen_incl 0 6 in
  { Diff_case.pool_w
  ; pool_u
  ; pool_b
  ; pool_r
  ; pool_g
  ; pool_c
  ; sources
  ; cost
  ; x
  ; life_budget
  }
;;

let%expect_test "cross-solver differential: tight-budget contention across 500 cases" =
  let payable_no_life = ref 0 in
  let payable_with_life = ref 0 in
  let unpayable = ref 0 in
  let positive_max_x = ref 0 in
  Quickcheck.test
    ~seed:(`Deterministic "core-vs-cr-mana-diff-tight-v1")
    ~trials:500
    ~shrinker:Diff_case.shrinker
    gen_tight_adversarial_case
    ~sexp_of:[%sexp_of: Diff_case.t]
    ~f:(fun tc ->
      assert_diff_case tc;
      let core_pool = Diff_case.to_core_pool tc in
      let core_cost = Cr_mana_cost.to_core tc.cost in
      (match
         Core_mana.Pool.pay_detailed
           ~x:tc.x
           ~life_budget:tc.life_budget
           core_pool
           core_cost
       with
       | None -> Int.incr unpayable
       | Some r when r.life_paid = 0 -> Int.incr payable_no_life
       | Some _ -> Int.incr payable_with_life);
      match Core_mana.Pool.max_x ~life_budget:tc.life_budget core_pool core_cost with
      | Some k when k > 0 -> Int.incr positive_max_x
      | _ -> ());
  assert (!payable_no_life > 0);
  assert (!payable_with_life > 0);
  assert (!unpayable > 0);
  assert (!positive_max_x > 0);
  print_endline "diff_tight_500_ok";
  [%expect {| diff_tight_500_ok |}]
;;

open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

module Production = struct
  type t =
    | Fixed of Color.t
    | Colorless
    | Any_color
    | Choice of Color.t list
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let dedup_preserve_order colors =
    let rec loop seen acc = function
      | [] -> List.rev acc
      | c :: rest ->
        if List.mem seen c ~equal:Color.equal
        then loop seen acc rest
        else loop (c :: seen) (c :: acc) rest
    in
    loop [] [] colors
  ;;

  let normalize = function
    | Choice [] -> Colorless
    | Choice [ c ] -> Fixed c
    | Choice cs ->
      (match dedup_preserve_order cs with
       | [] -> Colorless
       | [ c ] -> Fixed c
       | unique -> Choice unique)
    | other -> other
  ;;

  let colors = function
    | Fixed c -> [ c ]
    | Choice cs -> List.dedup_and_sort cs ~compare:Color.compare
    | Any_color -> Color.all
    | Colorless -> []
  ;;

  let can_produce_color t c =
    match t with
    | Fixed c' -> Color.equal c c'
    | Choice cs -> List.mem cs c ~equal:Color.equal
    | Any_color -> true
    | Colorless -> false
  ;;

  let to_string = function
    | Fixed c -> Color.to_symbol c
    | Colorless -> "C"
    | Any_color -> "Any"
    | Choice cs -> List.map cs ~f:Color.to_symbol |> String.concat ~sep:"/"
  ;;

  let of_string_opt s =
    match String.uppercase (String.strip s) with
    | "ANY" -> Some Any_color
    | "C" -> Some Colorless
    | tok ->
      let cols =
        String.split tok ~on:'/'
        |> List.filter_map ~f:(fun part ->
          if Int.equal (String.length part) 1 then Color.of_char part.[0] else None)
      in
      (match cols with
       | [] -> None
       | [ c ] -> Some (Fixed c)
       | cs -> Some (Choice cs))
  ;;
end

module Special_pip = struct
  type t =
    | Hybrid of Color.t * Color.t
    | Two_brid of Color.t
    | Colorless_hybrid of Color.t
    | Phyrexian of Color.t
    | Hybrid_phyrexian of Color.t * Color.t
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let cmc = function
    | Two_brid _ -> 2
    | Hybrid _ | Colorless_hybrid _ | Phyrexian _ | Hybrid_phyrexian _ -> 1
  ;;

  let colors = function
    | Hybrid (a, b) | Hybrid_phyrexian (a, b) ->
      List.dedup_and_sort [ a; b ] ~compare:Color.compare
    | Two_brid c | Colorless_hybrid c | Phyrexian c -> [ c ]
  ;;

  let is_phyrexian = function
    | Phyrexian _ | Hybrid_phyrexian _ -> true
    | Hybrid _ | Two_brid _ | Colorless_hybrid _ -> false
  ;;

  let to_string = function
    | Hybrid (a, b) ->
      if Color.equal a b
      then sprintf "{%s}" (Color.to_symbol a)
      else sprintf "{%s/%s}" (Color.to_symbol a) (Color.to_symbol b)
    | Two_brid c -> sprintf "{2/%s}" (Color.to_symbol c)
    | Colorless_hybrid c -> sprintf "{C/%s}" (Color.to_symbol c)
    | Phyrexian c -> sprintf "{%s/P}" (Color.to_symbol c)
    | Hybrid_phyrexian (a, b) ->
      if Color.equal a b
      then sprintf "{%s/P}" (Color.to_symbol a)
      else sprintf "{%s/%s/P}" (Color.to_symbol a) (Color.to_symbol b)
  ;;
end

module Cost = struct
  type t =
    { generic : int
    ; white : int
    ; blue : int
    ; black : int
    ; red : int
    ; green : int
    ; colorless : int
    ; snow : int [@default 0] [@sexp_drop_default.equal] [@yojson.default 0]
    ; x_count : int [@default 0] [@sexp_drop_default.equal] [@yojson.default 0]
    ; special_pips : Special_pip.t list
        [@default []] [@sexp_drop_default.equal] [@yojson.default []]
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let zero =
    { generic = 0
    ; white = 0
    ; blue = 0
    ; black = 0
    ; red = 0
    ; green = 0
    ; colorless = 0
    ; snow = 0
    ; x_count = 0
    ; special_pips = []
    }
  ;;

  let make
        ?(generic = 0)
        ?(white = 0)
        ?(blue = 0)
        ?(black = 0)
        ?(red = 0)
        ?(green = 0)
        ?(colorless = 0)
        ?(snow = 0)
        ?(x_count = 0)
        ?(special_pips = [])
        ()
    =
    { generic = Int.max 0 generic
    ; white = Int.max 0 white
    ; blue = Int.max 0 blue
    ; black = Int.max 0 black
    ; red = Int.max 0 red
    ; green = Int.max 0 green
    ; colorless = Int.max 0 colorless
    ; snow = Int.max 0 snow
    ; x_count = Int.max 0 x_count
    ; special_pips
    }
  ;;

  let of_generic_and_colors ~generic ~colored =
    let base = { zero with generic = Int.max 0 generic } in
    List.fold colored ~init:base ~f:(fun acc -> function
      | Color.White -> { acc with white = acc.white + 1 }
      | Blue -> { acc with blue = acc.blue + 1 }
      | Black -> { acc with black = acc.black + 1 }
      | Red -> { acc with red = acc.red + 1 }
      | Green -> { acc with green = acc.green + 1 })
  ;;

  let add_generic t n = { t with generic = t.generic + Int.max 0 n }

  let cmc t =
    t.generic
    + t.white
    + t.blue
    + t.black
    + t.red
    + t.green
    + t.colorless
    + t.snow
    + List.sum (module Int) t.special_pips ~f:Special_pip.cmc
  ;;

  let mana_value ?(x = 0) t = cmc t + (Int.max 0 x * t.x_count)
  let has_x t = t.x_count > 0
  let phyrexian_count t = List.count t.special_pips ~f:Special_pip.is_phyrexian
  let has_phyrexian t = phyrexian_count t > 0

  let colors t =
    let base =
      List.filter Color.all ~f:(function
        | White -> t.white > 0
        | Blue -> t.blue > 0
        | Black -> t.black > 0
        | Red -> t.red > 0
        | Green -> t.green > 0)
    in
    let special = List.concat_map t.special_pips ~f:Special_pip.colors in
    List.dedup_and_sort (base @ special) ~compare:Color.compare
  ;;

  let color_identity t = Color_identity.of_list (colors t)

  let to_string t =
    if cmc t = 0 && t.x_count = 0
    then "{0}"
    else (
      let buf = Buffer.create 16 in
      let add_pips ch n =
        for _ = 1 to n do
          Buffer.add_char buf '{';
          Buffer.add_char buf ch;
          Buffer.add_char buf '}'
        done
      in
      add_pips 'X' t.x_count;
      if t.generic > 0 then bprintf buf "{%d}" t.generic;
      add_pips 'C' t.colorless;
      add_pips 'S' t.snow;
      add_pips 'W' t.white;
      add_pips 'U' t.blue;
      add_pips 'B' t.black;
      add_pips 'R' t.red;
      add_pips 'G' t.green;
      List.iter t.special_pips ~f:(fun pip ->
        Buffer.add_string buf (Special_pip.to_string pip));
      Buffer.contents buf)
  ;;

  let parse_decimal_nonneg s =
    if (not (String.is_empty s)) && String.for_all s ~f:Char.is_digit
    then (
      match Int.of_string_opt s with
      | Some n when n >= 0 -> Some n
      | _ -> None)
    else None
  ;;

  let parse_slash_symbol sym parts =
    let single_color s =
      if Int.equal (String.length s) 1 then Color.of_char s.[0] else None
    in
    match parts with
    | [ a; b ] ->
      (match a, b with
       | "2", c_s | c_s, "2" ->
         (match single_color c_s with
          | Some c -> Ok (Special_pip.Two_brid c)
          | None -> Or_error.error_s [%message "Invalid twobrid mana symbol" (sym : string)])
       | "C", c_s | c_s, "C" ->
         (match single_color c_s with
          | Some c -> Ok (Special_pip.Colorless_hybrid c)
          | None ->
            Or_error.error_s [%message "Invalid colorless-hybrid mana symbol" (sym : string)])
       | "P", c_s | c_s, "P" ->
         (match single_color c_s with
          | Some c -> Ok (Special_pip.Phyrexian c)
          | None ->
            Or_error.error_s [%message "Invalid Phyrexian mana symbol" (sym : string)])
       | c1_s, c2_s ->
         (match single_color c1_s, single_color c2_s with
          | Some c1, Some c2 when not (Color.equal c1 c2) ->
            Ok (Special_pip.Hybrid (c1, c2))
          | Some _, Some _ ->
            Or_error.error_s
              [%message "Hybrid mana symbol requires two distinct colors" (sym : string)]
          | _ -> Or_error.error_s [%message "Invalid hybrid mana symbol" (sym : string)]))
    | [ a; b; "P" ] | [ "P"; a; b ] ->
      (match single_color a, single_color b with
       | Some c1, Some c2 when not (Color.equal c1 c2) ->
         Ok (Special_pip.Hybrid_phyrexian (c1, c2))
       | Some _, Some _ ->
         Or_error.error_s
           [%message
             "Hybrid Phyrexian mana symbol requires two distinct colors" (sym : string)]
       | _ ->
         Or_error.error_s [%message "Invalid hybrid Phyrexian mana symbol" (sym : string)])
    | _ -> Or_error.error_s [%message "Invalid compound mana symbol" (sym : string)]
  ;;

  let add_symbol t sym =
    let upper = String.uppercase (String.strip sym) in
    match upper with
    | "" -> Or_error.error_s [%message "Empty mana symbol" (sym : string)]
    | "W" -> Ok { t with white = t.white + 1 }
    | "U" -> Ok { t with blue = t.blue + 1 }
    | "B" -> Ok { t with black = t.black + 1 }
    | "R" -> Ok { t with red = t.red + 1 }
    | "G" -> Ok { t with green = t.green + 1 }
    | "C" -> Ok { t with colorless = t.colorless + 1 }
    | "S" -> Ok { t with snow = t.snow + 1 }
    | "X" -> Ok { t with x_count = t.x_count + 1 }
    | s when String.mem s '/' ->
      let parts = String.split s ~on:'/' |> List.map ~f:String.strip in
      Or_error.map (parse_slash_symbol sym parts) ~f:(fun pip ->
        { t with special_pips = t.special_pips @ [ pip ] })
    | s ->
      (match parse_decimal_nonneg s with
       | Some n -> Ok { t with generic = t.generic + n }
       | None -> Or_error.error_s [%message "Invalid mana symbol" (sym : string)])
  ;;

  let of_string s =
    let s = String.strip s in
    if String.is_empty s
    then Ok zero
    else if String.mem s '{'
    then (
      let len = String.length s in
      let rec loop i cost =
        if i >= len
        then Ok cost
        else if Char.is_whitespace s.[i]
        then loop (i + 1) cost
        else if Char.equal s.[i] '{'
        then (
          match String.index_from s (i + 1) '}' with
          | None -> Or_error.error_s [%message "Unclosed '{' in mana cost" (s : string)]
          | Some j ->
            let sym = String.sub s ~pos:(i + 1) ~len:(j - i - 1) in
            Or_error.bind (add_symbol cost sym) ~f:(fun next -> loop (j + 1) next))
        else
          Or_error.error_s
            [%message
              "Unexpected character in mana cost" ~char:(s.[i] : char) (s : string)]
      in
      loop 0 zero)
    else (
      (* Compact unbraced syntax: optional leading X's, optional single decimal
         generic count, followed by single-letter pips (W/U/B/R/G/C/S).
         Rejects numeric-prefix literals like "0x10", "0b11", "1_0", or digits
         after colored pips. *)
      let len = String.length s in
      let rec loop i state cost =
        if i >= len
        then Ok cost
        else (
          let ch = s.[i] in
          if Char.is_whitespace ch
          then loop (i + 1) state cost
          else if Char.is_digit ch
          then (
            match state with
            | `Leading_x ->
              let j = ref (i + 1) in
              while !j < len && Char.is_digit s.[!j] do
                Int.incr j
              done;
              let num = String.sub s ~pos:i ~len:(!j - i) in
              Or_error.bind (add_symbol cost num) ~f:(fun next -> loop !j `Pips next)
            | `Pips ->
              Or_error.error_s
                [%message
                  "Unexpected digit in compact mana cost" ~char:(ch : char) (s : string)])
          else (
            match Char.uppercase ch with
            | 'X' ->
              (match state with
               | `Leading_x ->
                 Or_error.bind (add_symbol cost "X") ~f:(fun next ->
                   loop (i + 1) `Leading_x next)
               | `Pips ->
                 Or_error.error_s
                   [%message
                     "Unexpected 'X' after generic or colored pips in compact mana cost"
                       (s : string)])
            | _ ->
              Or_error.bind
                (add_symbol cost (Char.to_string ch))
                ~f:(fun next -> loop (i + 1) `Pips next)))
      in
      loop 0 `Leading_x zero)
  ;;

  let of_string_exn s = Or_error.ok_exn (of_string s)
end

module Pool = struct
  type t =
    { white : int
    ; blue : int
    ; black : int
    ; red : int
    ; green : int
    ; colorless : int
    ; any : int
    ; choices : Color.t list list
    ; snow_units : Production.t list
        [@default []] [@sexp_drop_default.equal] [@yojson.default []]
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  module Payment_result = struct
    type pool = t [@@deriving sexp, bin_io, compare, equal, yojson]

    type t =
      { remaining : pool
      ; life_paid : int
      ; x_value : int
      }
    [@@deriving sexp, bin_io, compare, equal, yojson]
  end

  let empty =
    { white = 0
    ; blue = 0
    ; black = 0
    ; red = 0
    ; green = 0
    ; colorless = 0
    ; any = 0
    ; choices = []
    ; snow_units = []
    }
  ;;

  let total t =
    t.white
    + t.blue
    + t.black
    + t.red
    + t.green
    + t.colorless
    + t.any
    + List.length t.choices
    + List.length t.snow_units
  ;;

  let snow_count t = List.length t.snow_units

  let add ?(amount = 1) ?(snow = false) (production : Production.t) t =
    if amount <= 0
    then t
    else (
      let norm = Production.normalize production in
      if snow
      then (
        let added = List.init amount ~f:(fun _ -> norm) in
        { t with snow_units = added @ t.snow_units })
      else (
        match norm with
        | Fixed White -> { t with white = t.white + amount }
        | Fixed Blue -> { t with blue = t.blue + amount }
        | Fixed Black -> { t with black = t.black + amount }
        | Fixed Red -> { t with red = t.red + amount }
        | Fixed Green -> { t with green = t.green + amount }
        | Colorless -> { t with colorless = t.colorless + amount }
        | Any_color -> { t with any = t.any + amount }
        | Choice cs ->
          let added = List.init amount ~f:(fun _ -> cs) in
          { t with choices = added @ t.choices }))
  ;;

  let merge a b =
    { white = a.white + b.white
    ; blue = a.blue + b.blue
    ; black = a.black + b.black
    ; red = a.red + b.red
    ; green = a.green + b.green
    ; colorless = a.colorless + b.colorless
    ; any = a.any + b.any
    ; choices = a.choices @ b.choices
    ; snow_units = a.snow_units @ b.snow_units
    }
  ;;

  (* === Exact Min-Cost Bipartite Pip Solver ===
     Tie-breaking / flexibility policy:
     - Minimizes life paid for Phyrexian pips first (life edge cost = 10_000_000).
     - Maximizes remaining total mana second (twobrid {2} fallback cost = 50_000).
     - Minimizes unit flexibility cost third:
         Colorless (1) < Fixed (2) < Choice (20 + len) < Any_color (100),
       with snow units carrying +1000 so snow mana is preserved unless needed.
     - Note: Spending Choice (22..25) before Any_color (100) intentionally keeps
       the most flexible mana in the pool (better play for holding interaction
       compared to the legacy goldfish match_deficits heuristic). *)

  type pip_req =
    | Req_color of Color.t
    | Req_colorless
    | Req_snow
    | Req_hybrid of Color.t * Color.t
    | Req_colorless_hybrid of Color.t
    | Req_twobrid of Color.t
    | Req_phyrexian of Color.t
    | Req_hybrid_phyrexian of Color.t * Color.t

  type unit_origin =
    | Orig_white
    | Orig_blue
    | Orig_black
    | Orig_red
    | Orig_green
    | Orig_colorless
    | Orig_any
    | Orig_choice of int
    | Orig_snow of int

  type supply_unit =
    { prod : Production.t
    ; is_snow : bool
    ; spend_cost : int
    ; origin : unit_origin
    }

  let prod_flex_cost = function
    | Production.Colorless -> 1
    | Fixed _ -> 2
    | Choice cs -> 20 + List.length cs
    | Any_color -> 100
  ;;

  let unit_can_pay (u : supply_unit) (req : pip_req) =
    match req with
    | Req_snow -> u.is_snow
    | Req_colorless ->
      (match u.prod with
       | Colorless -> true
       | Fixed _ | Choice _ | Any_color -> false)
    | Req_color c | Req_twobrid c | Req_phyrexian c -> Production.can_produce_color u.prod c
    | Req_hybrid (c1, c2) | Req_hybrid_phyrexian (c1, c2) ->
      Production.can_produce_color u.prod c1 || Production.can_produce_color u.prod c2
    | Req_colorless_hybrid c ->
      (match u.prod with
       | Colorless -> true
       | _ -> Production.can_produce_color u.prod c)
  ;;

  let is_phyrexian_req = function
    | Req_phyrexian _ | Req_hybrid_phyrexian _ -> true
    | _ -> false
  ;;

  let is_twobrid_req = function
    | Req_twobrid _ -> true
    | _ -> false
  ;;

  (* Build capped supply unit array: at most [cap] copies of each fixed/any/colorless
     bucket can ever participate in matching [cap] specific pips. *)
  let supply_units_for_matching ~cap (pool : t) : supply_unit array =
    let q = Queue.create () in
    let add_n count ~prod ~origin =
      let n = Int.min cap count in
      let spend_cost = prod_flex_cost prod in
      for _ = 1 to n do
        Queue.enqueue q { prod; is_snow = false; spend_cost; origin }
      done
    in
    add_n pool.colorless ~prod:Colorless ~origin:Orig_colorless;
    add_n pool.white ~prod:(Fixed White) ~origin:Orig_white;
    add_n pool.blue ~prod:(Fixed Blue) ~origin:Orig_blue;
    add_n pool.black ~prod:(Fixed Black) ~origin:Orig_black;
    add_n pool.red ~prod:(Fixed Red) ~origin:Orig_red;
    add_n pool.green ~prod:(Fixed Green) ~origin:Orig_green;
    (* Order choices ascending by length so smaller choices are preferred on ties *)
    let indexed_choices =
      List.mapi pool.choices ~f:(fun idx cs -> idx, cs)
      |> List.sort ~compare:(fun (_, a) (_, b) -> Int.compare (List.length a) (List.length b))
    in
    List.iter indexed_choices ~f:(fun (idx, cs) ->
      let prod = Production.Choice cs in
      Queue.enqueue
        q
        { prod; is_snow = false; spend_cost = prod_flex_cost prod; origin = Orig_choice idx });
    add_n pool.any ~prod:Any_color ~origin:Orig_any;
    (* Snow units carry +1000 cost so non-snow units are preserved when snow isn't required *)
    let indexed_snow =
      List.mapi pool.snow_units ~f:(fun idx prod -> idx, prod)
      |> List.sort ~compare:(fun (_, a) (_, b) ->
        Int.compare (prod_flex_cost a) (prod_flex_cost b))
    in
    List.iter indexed_snow ~f:(fun (idx, prod) ->
      Queue.enqueue
        q
        { prod
        ; is_snow = true
        ; spend_cost = 1000 + prod_flex_cost prod
        ; origin = Orig_snow idx
        });
    Queue.to_array q
  ;;

  type edge =
    { to_node : int
    ; rev : int
    ; mutable cap : int
    ; cost : int
    }

  (* Polynomial-time exact min-cost max-flow for a fixed exact Phyrexian life-pip
     count [life_pips] and twobrid-{2} cap [twobrid_cap].
     Returns [Some (used_unit_indices, twobrid_generic_used)] iff all [m] pips
     can be satisfied. *)
  let solve_min_cost_matching_with_specials
        ~life_pips
        ~twobrid_cap
        (reqs : pip_req array)
        (units : supply_unit array)
    : (int list * int) option
    =
    let m = Array.length reqs in
    let r = Array.length units in
    if m = 0
    then Some ([], 0)
    else if r + life_pips + twobrid_cap < m
    then None
    else (
      let source = 0 in
      let right_base = 1 + m in
      let life_node = right_base + r in
      let twobrid_node = life_node + 1 in
      let sink = twobrid_node + 1 in
      let n_nodes = sink + 1 in
      let adj = Array.init n_nodes ~f:(fun _ -> Queue.create ()) in
      let add_edge u v cap cost =
        let u_idx = Queue.length adj.(u) in
        let v_idx = Queue.length adj.(v) in
        Queue.enqueue adj.(u) { to_node = v; rev = v_idx; cap; cost };
        Queue.enqueue adj.(v) { to_node = u; rev = u_idx; cap = 0; cost = -cost }
      in
      for i = 0 to m - 1 do
        add_edge source (1 + i) 1 0
      done;
      for i = 0 to m - 1 do
        let req = reqs.(i) in
        for j = 0 to r - 1 do
          if unit_can_pay units.(j) req then add_edge (1 + i) (right_base + j) 1 0
        done;
        if life_pips > 0 && is_phyrexian_req req
        then add_edge (1 + i) life_node 1 0;
        if twobrid_cap > 0 && is_twobrid_req req
        then add_edge (1 + i) twobrid_node 1 0
      done;
      for j = 0 to r - 1 do
        add_edge (right_base + j) sink 1 units.(j).spend_cost
      done;
      (* Because we iterate [life_pips] ascending starting from the minimum
         feasible count, any [life_pips > 0] is strictly required (lower counts
         already failed). Giving [life_node -> sink] negative cost ensures
         SPFA saturates exactly [life_pips] Phyrexian pips on the life edge
         while choosing which Phyrexian pips minimize (twobrid_generic, spend_cost). *)
      (* Scale weights dynamically with [m] so lexicographic priority is exact for
         arbitrary cost sizes: life_pips > twobrid_generic > sum(spend_cost). *)
      let twobrid_cost = (m + 1) * 2_000 in
      let life_neg_cost = -((m + 1) * twobrid_cost * 2) in
      if life_pips > 0 then add_edge life_node sink life_pips life_neg_cost;
      if twobrid_cap > 0 then add_edge twobrid_node sink twobrid_cap twobrid_cost;
      let graph = Array.map adj ~f:Queue.to_array in
      let inf = 1_000_000_000_000_000 in
      let total_flow = ref 0 in
      let dist = Array.create ~len:n_nodes inf in
      let parent_v = Array.create ~len:n_nodes (-1) in
      let parent_e = Array.create ~len:n_nodes (-1) in
      let in_queue = Array.create ~len:n_nodes false in
      let continue = ref true in
      while !continue && !total_flow < m do
        Array.fill dist ~pos:0 ~len:n_nodes inf;
        Array.fill parent_v ~pos:0 ~len:n_nodes (-1);
        Array.fill parent_e ~pos:0 ~len:n_nodes (-1);
        Array.fill in_queue ~pos:0 ~len:n_nodes false;
        dist.(source) <- 0;
        let q = Queue.create () in
        Queue.enqueue q source;
        in_queue.(source) <- true;
        while not (Queue.is_empty q) do
          let u = Queue.dequeue_exn q in
          in_queue.(u) <- false;
          let edges = graph.(u) in
          for ei = 0 to Array.length edges - 1 do
            let e = edges.(ei) in
            if e.cap > 0 && dist.(u) + e.cost < dist.(e.to_node)
            then (
              dist.(e.to_node) <- dist.(u) + e.cost;
              parent_v.(e.to_node) <- u;
              parent_e.(e.to_node) <- ei;
              if not in_queue.(e.to_node)
              then (
                Queue.enqueue q e.to_node;
                in_queue.(e.to_node) <- true))
          done
        done;
        if dist.(sink) >= inf
        then continue := false
        else (
          let cur = ref sink in
          while !cur <> source do
            let prev = parent_v.(!cur) in
            let ei = parent_e.(!cur) in
            let e = graph.(prev).(ei) in
            e.cap <- e.cap - 1;
            graph.(!cur).(e.rev).cap <- graph.(!cur).(e.rev).cap + 1;
            cur := prev
          done;
          Int.incr total_flow)
      done;
      if !total_flow < m
      then None
      else (
        let used_units = Queue.create () in
        for j = 0 to r - 1 do
          let right_node = right_base + j in
          let edges = graph.(right_node) in
          let used =
            Array.exists edges ~f:(fun e -> Int.equal e.to_node sink && Int.equal e.cap 0)
          in
          if used then Queue.enqueue used_units j
        done;
        let twobrid_used =
          if twobrid_cap <= 0
          then 0
          else (
            let rem_cap =
              Array.find_map graph.(twobrid_node) ~f:(fun e ->
                Option.some_if (Int.equal e.to_node sink) e.cap)
              |> Option.value ~default:twobrid_cap
            in
            twobrid_cap - rem_cap)
        in
        Some (Queue.to_list used_units, twobrid_used)))
  ;;

  let remove_matched_units (pool : t) (units : supply_unit array) (used_indices : int list) : t =
    let white = ref pool.white in
    let blue = ref pool.blue in
    let black = ref pool.black in
    let red = ref pool.red in
    let green = ref pool.green in
    let colorless = ref pool.colorless in
    let any = ref pool.any in
    let has_choice_used = ref false in
    let has_snow_used = ref false in
    let choice_len = List.length pool.choices in
    let snow_len = List.length pool.snow_units in
    let used_choices =
      if choice_len = 0 then [||] else Array.create ~len:choice_len false
    in
    let used_snow = if snow_len = 0 then [||] else Array.create ~len:snow_len false in
    List.iter used_indices ~f:(fun idx ->
      match units.(idx).origin with
      | Orig_white -> Int.decr white
      | Orig_blue -> Int.decr blue
      | Orig_black -> Int.decr black
      | Orig_red -> Int.decr red
      | Orig_green -> Int.decr green
      | Orig_colorless -> Int.decr colorless
      | Orig_any -> Int.decr any
      | Orig_choice ci ->
        has_choice_used := true;
        used_choices.(ci) <- true
      | Orig_snow si ->
        has_snow_used := true;
        used_snow.(si) <- true);
    let choices =
      if not !has_choice_used
      then pool.choices
      else List.filteri pool.choices ~f:(fun idx _ -> not used_choices.(idx))
    in
    let snow_units =
      if not !has_snow_used
      then pool.snow_units
      else List.filteri pool.snow_units ~f:(fun idx _ -> not used_snow.(idx))
    in
    { white = !white
    ; blue = !blue
    ; black = !black
    ; red = !red
    ; green = !green
    ; colorless = !colorless
    ; any = !any
    ; choices
    ; snow_units
    }
  ;;

  let pay_generic amount t =
    if amount <= 0
    then Some t
    else if total t < amount
    then None
    else (
      let rem = ref amount in
      let take avail =
        let used = Int.min !rem avail in
        rem := !rem - used;
        avail - used
      in
      let colorless = take t.colorless in
      let white, blue, black, red, green =
        if !rem = 0
        then t.white, t.blue, t.black, t.red, t.green
        else (
          (* Stable descending sort of the 5 fixed color counts without allocating a Hashtbl *)
          let order = [| 0; 1; 2; 3; 4 |] in
          let counts = [| t.white; t.blue; t.black; t.red; t.green |] in
          for i = 1 to 4 do
            let key_idx = order.(i) in
            let key_cnt = counts.(key_idx) in
            let j = ref (i - 1) in
            while !j >= 0 && counts.(order.(!j)) < key_cnt do
              order.(!j + 1) <- order.(!j);
              Int.decr j
            done;
            order.(!j + 1) <- key_idx
          done;
          for i = 0 to 4 do
            if !rem > 0
            then (
              let idx = order.(i) in
              counts.(idx) <- take counts.(idx))
          done;
          counts.(0), counts.(1), counts.(2), counts.(3), counts.(4))
      in
      let choices =
        if !rem = 0 || List.is_empty t.choices
        then t.choices
        else (
          let sorted_choices =
            List.sort t.choices ~compare:(fun a b ->
              Int.compare (List.length a) (List.length b))
          in
          let choices_used = Int.min !rem (List.length sorted_choices) in
          rem := !rem - choices_used;
          List.drop sorted_choices choices_used)
      in
      let any = if !rem = 0 then t.any else take t.any in
      let snow_units =
        if !rem = 0 || List.is_empty t.snow_units
        then t.snow_units
        else (
          let sorted_snow =
            List.sort t.snow_units ~compare:(fun a b ->
              Int.compare (prod_flex_cost a) (prod_flex_cost b))
          in
          let snow_used = Int.min !rem (List.length sorted_snow) in
          rem := !rem - snow_used;
          List.drop sorted_snow snow_used)
      in
      if !rem = 0
      then
        Some
          { white
          ; blue
          ; black
          ; red
          ; green
          ; colorless
          ; any
          ; choices
          ; snow_units
          }
      else None)
  ;;

  let safe_base_generic ~total_avail ~x_val (cost : Cost.t) =
    if x_val > 0 && cost.x_count > 0 && x_val > total_avail / cost.x_count
    then None
    else (
      let x_generic = x_val * cost.x_count in
      if cost.generic > total_avail - x_generic
      then None
      else Some (cost.generic + x_generic))
  ;;

  let all_pip_requirements (cost : Cost.t) =
    let reqs = Queue.create () in
    let enqueue_n n req =
      for _ = 1 to n do
        Queue.enqueue reqs req
      done
    in
    enqueue_n cost.colorless Req_colorless;
    enqueue_n cost.snow Req_snow;
    enqueue_n cost.white (Req_color White);
    enqueue_n cost.blue (Req_color Blue);
    enqueue_n cost.black (Req_color Black);
    enqueue_n cost.red (Req_color Red);
    enqueue_n cost.green (Req_color Green);
    let phy_count = ref 0 in
    let twobrid_count = ref 0 in
    List.iter cost.special_pips ~f:(function
      | Special_pip.Hybrid (a, b) -> Queue.enqueue reqs (Req_hybrid (a, b))
      | Colorless_hybrid c -> Queue.enqueue reqs (Req_colorless_hybrid c)
      | Two_brid c ->
        Int.incr twobrid_count;
        Queue.enqueue reqs (Req_twobrid c)
      | Phyrexian c ->
        Int.incr phy_count;
        Queue.enqueue reqs (Req_phyrexian c)
      | Hybrid_phyrexian (a, b) ->
        Int.incr phy_count;
        Queue.enqueue reqs (Req_hybrid_phyrexian (a, b)));
    Queue.to_array reqs, !phy_count, !twobrid_count
  ;;

  let pay_detailed_full ?(x = 0) ?(life_budget = 0) t (cost : Cost.t)
    : Payment_result.t option
    =
    let x_val = Int.max 0 x in
    let life_budget = Int.max 0 life_budget in
    let total_avail = total t in
    match safe_base_generic ~total_avail ~x_val cost with
    | None -> None
    | Some base_generic ->
      let reqs, phy_count, twobrid_count = all_pip_requirements cost in
      let m = Array.length reqs in
      let slack = total_avail - m - base_generic in
      let max_life_pips = Int.min phy_count (life_budget / 2) in
      let min_life_pips = Int.max 0 (-slack) in
      if min_life_pips > max_life_pips
      then None
      else (
        let units = supply_units_for_matching ~cap:m t in
        let rec try_life l =
          if l > max_life_pips
          then None
          else (
            let twobrid_cap = Int.min twobrid_count (slack + l) in
            match
              solve_min_cost_matching_with_specials ~life_pips:l ~twobrid_cap reqs units
            with
            | None -> try_life (l + 1)
            | Some (used_indices, twobrid_generic_used) ->
              let after_specific = remove_matched_units t units used_indices in
              let total_generic = base_generic + (2 * twobrid_generic_used) in
              (match pay_generic total_generic after_specific with
               | None -> try_life (l + 1)
               | Some remaining ->
                 Some
                   { Payment_result.remaining
                   ; life_paid = 2 * l
                   ; x_value = x_val
                   }))
        in
        try_life min_life_pips)
  ;;

  (* Remove the single best matching choice (minimal length, earliest index on tie)
     for color [col], preserving exact order of all remaining choices. *)
  let remove_best_choice_for_color (choices : Color.t list list) (col : Color.t)
    : Color.t list list option
    =
    let best_idx = ref (-1) in
    let best_len = ref Int.max_value in
    List.iteri choices ~f:(fun idx cs ->
      let len = List.length cs in
      if len < !best_len && List.mem cs col ~equal:Color.equal
      then (
        best_idx := idx;
        best_len := len));
    if !best_idx < 0
    then None
    else (
      let target = !best_idx in
      Some (List.filteri choices ~f:(fun idx _ -> not (Int.equal idx target))))
  ;;

  (* Zero-allocation fast path for plain costs (no snow, no special pips, no snow units).
     Mathematically identical to [pay_detailed_full]:
     - Non-snow Fixed units can only pay their own color and have cost 2 < Choice (22+) < Any (100),
       so consuming min(t.color, cost.color) is always uniquely optimal.
     - Remaining deficits are paid by Choice (min length) before Any_color. *)
  let pay_detailed_plain ~x_val ~total_avail ~base_generic (t : t) (cost : Cost.t)
    : Payment_result.t option
    =
    let spec_needed =
      cost.colorless + cost.white + cost.blue + cost.black + cost.red + cost.green
    in
    if spec_needed > total_avail - base_generic || t.colorless < cost.colorless
    then None
    else (
      let colorless = t.colorless - cost.colorless in
      let white, dw =
        if t.white >= cost.white then t.white - cost.white, 0 else 0, cost.white - t.white
      in
      let blue, du =
        if t.blue >= cost.blue then t.blue - cost.blue, 0 else 0, cost.blue - t.blue
      in
      let black, db =
        if t.black >= cost.black then t.black - cost.black, 0 else 0, cost.black - t.black
      in
      let red, dr =
        if t.red >= cost.red then t.red - cost.red, 0 else 0, cost.red - t.red
      in
      let green, dg =
        if t.green >= cost.green then t.green - cost.green, 0 else 0, cost.green - t.green
      in
      let total_deficits = dw + du + db + dr + dg in
      let finish after_colored =
        match pay_generic base_generic after_colored with
        | None -> None
        | Some remaining ->
          Some { Payment_result.remaining; life_paid = 0; x_value = x_val }
      in
      if total_deficits = 0
      then finish { t with white; blue; black; red; green; colorless }
      else if List.is_empty t.choices
      then
        if t.any < total_deficits
        then None
        else
          finish
            { t with white; blue; black; red; green; colorless; any = t.any - total_deficits }
      else if total_deficits = 1
      then (
        let col =
          if dw = 1
          then Color.White
          else if du = 1
          then Color.Blue
          else if db = 1
          then Color.Black
          else if dr = 1
          then Color.Red
          else Color.Green
        in
        match remove_best_choice_for_color t.choices col with
        | Some choices ->
          finish { t with white; blue; black; red; green; colorless; choices }
        | None ->
          if t.any < 1
          then None
          else finish { t with white; blue; black; red; green; colorless; any = t.any - 1 })
      else if List.length t.choices + t.any < total_deficits
      then None
      else (
        (* Reduced bipartite matching over ONLY the remaining deficits vs choices + any *)
        let reqs = Array.create ~len:total_deficits (Req_color White) in
        let pos = ref 0 in
        let fill n col =
          for _ = 1 to n do
            reqs.(!pos) <- Req_color col;
            Int.incr pos
          done
        in
        fill dw Color.White;
        fill du Color.Blue;
        fill db Color.Black;
        fill dr Color.Red;
        fill dg Color.Green;
        let sub_pool = { empty with any = t.any; choices = t.choices } in
        let units = supply_units_for_matching ~cap:total_deficits sub_pool in
        match
          solve_min_cost_matching_with_specials ~life_pips:0 ~twobrid_cap:0 reqs units
        with
        | None -> None
        | Some (used_indices, _) ->
          let after_sub = remove_matched_units sub_pool units used_indices in
          finish
            { t with
              white
            ; blue
            ; black
            ; red
            ; green
            ; colorless
            ; any = after_sub.any
            ; choices = after_sub.choices
            }))
  ;;

  let pay_detailed ?(x = 0) ?(life_budget = 0) t (cost : Cost.t) : Payment_result.t option =
    let x_val = Int.max 0 x in
    let total_avail = total t in
    match safe_base_generic ~total_avail ~x_val cost with
    | None -> None
    | Some base_generic ->
      if cost.snow = 0 && List.is_empty cost.special_pips && List.is_empty t.snow_units
      then pay_detailed_plain ~x_val ~total_avail ~base_generic t cost
      else pay_detailed_full ~x:x_val ~life_budget t cost
  ;;

  let pay ?x ?life_budget t cost =
    Option.map (pay_detailed ?x ?life_budget t cost) ~f:(fun r -> r.remaining)
  ;;

  let can_pay ?(x = 0) ?(life_budget = 0) t (cost : Cost.t) =
    let x_val = Int.max 0 x in
    let total_avail = total t in
    match safe_base_generic ~total_avail ~x_val cost with
    | None -> false
    | Some base_generic ->
      if cost.snow = 0 && List.is_empty cost.special_pips && List.is_empty t.snow_units
      then (
        let spec_needed =
          cost.colorless + cost.white + cost.blue + cost.black + cost.red + cost.green
        in
        if spec_needed > total_avail - base_generic || t.colorless < cost.colorless
        then false
        else (
          let dw = Int.max 0 (cost.white - t.white) in
          let du = Int.max 0 (cost.blue - t.blue) in
          let db = Int.max 0 (cost.black - t.black) in
          let dr = Int.max 0 (cost.red - t.red) in
          let dg = Int.max 0 (cost.green - t.green) in
          let total_deficits = dw + du + db + dr + dg in
          if total_deficits = 0
          then true
          else if List.is_empty t.choices
          then t.any >= total_deficits
          else if total_deficits = 1
          then
            t.any >= 1
            ||
            let col =
              if dw = 1
              then Color.White
              else if du = 1
              then Color.Blue
              else if db = 1
              then Color.Black
              else if dr = 1
              then Color.Red
              else Color.Green
            in
            List.exists t.choices ~f:(fun cs -> List.mem cs col ~equal:Color.equal)
          else if List.length t.choices + t.any < total_deficits
          then false
          else Option.is_some (pay_detailed_plain ~x_val ~total_avail ~base_generic t cost)))
      else Option.is_some (pay_detailed_full ~x:x_val ~life_budget t cost)
  ;;

  let max_x ?(life_budget = 0) t (cost : Cost.t) =
    if not (can_pay ~x:0 ~life_budget t cost)
    then None
    else if cost.x_count <= 0
    then Some 0
    else (
      let upper = total t / cost.x_count in
      let rec bsearch lo hi =
        if lo >= hi
        then lo
        else (
          let mid = lo + ((hi - lo + 1) / 2) in
          if can_pay ~x:mid ~life_budget t cost
          then bsearch mid hi
          else bsearch lo (mid - 1))
      in
      Some (bsearch 0 upper))
  ;;

  let to_string t =
    let parts =
      List.filter_opt
        [ Option.some_if (t.white > 0) (sprintf "%dW" t.white)
        ; Option.some_if (t.blue > 0) (sprintf "%dU" t.blue)
        ; Option.some_if (t.black > 0) (sprintf "%dB" t.black)
        ; Option.some_if (t.red > 0) (sprintf "%dR" t.red)
        ; Option.some_if (t.green > 0) (sprintf "%dG" t.green)
        ; Option.some_if (t.colorless > 0) (sprintf "%dC" t.colorless)
        ; Option.some_if (t.any > 0) (sprintf "%dAny" t.any)
        ; Option.some_if
            (not (List.is_empty t.choices))
            (sprintf "%dFlex" (List.length t.choices))
        ; Option.some_if
            (not (List.is_empty t.snow_units))
            (sprintf "%dSnow" (List.length t.snow_units))
        ]
    in
    if List.is_empty parts then "0" else String.concat parts ~sep:" "
  ;;
end

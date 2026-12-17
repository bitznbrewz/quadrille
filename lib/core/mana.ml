open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

(* Portable, zero-allocation WUBRG color helpers so [Mana] hot paths cross
   OxCaml's [portable] mode without requiring changes to [Color.mli]. *)
let color_to_int = function
  | Color.White -> 0
  | Blue -> 1
  | Black -> 2
  | Red -> 3
  | Green -> 4
;;

let color_bit c = 1 lsl color_to_int c
let color_equal a b = Int.equal (color_to_int a) (color_to_int b)
let color_compare a b = Int.compare (color_to_int a) (color_to_int b)
let all_colors : Color.t list = [ White; Blue; Black; Red; Green ]

let rec color_mem cs c =
  match cs with
  | [] -> false
  | x :: tl -> color_equal x c || color_mem tl c
;;

let choice_mask cs =
  let rec loop acc = function
    | [] -> acc
    | c :: tl -> loop (acc lor color_bit c) tl
  in
  loop 0 cs
;;

module Production = struct
  type t =
    | Fixed of Color.t
    | Colorless
    | Any_color
    | Choice of Color.t list
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let dedup_preserve_order colors =
    let rec loop seen_mask acc = function
      | [] -> List.rev acc
      | c :: rest ->
        let bit = color_bit c in
        if seen_mask land bit <> 0
        then loop seen_mask acc rest
        else loop (seen_mask lor bit) (c :: acc) rest
    in
    loop 0 [] colors
  ;;

  let normalize = function
    | Choice [] -> Colorless
    | Choice [ c ] -> Fixed c
    | Choice ([ a; b ] as cs) -> if color_equal a b then Fixed a else Choice cs
    | Choice cs ->
      (match dedup_preserve_order cs with
       | [] -> Colorless
       | [ c ] -> Fixed c
       | unique -> Choice unique)
    | other -> other
  ;;

  let colors = function
    | Fixed c -> [ c ]
    | Choice cs -> List.dedup_and_sort cs ~compare:color_compare
    | Any_color -> all_colors
    | Colorless -> []
  ;;

  let can_produce_color t c =
    match t with
    | Fixed c' -> color_equal c c'
    | Choice cs -> color_mem cs c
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
      List.dedup_and_sort [ a; b ] ~compare:color_compare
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

  let add_generic t n = { t with generic = Int.max 0 t.generic + Int.max 0 n }

  let cmc t =
    let rec sum_special acc = function
      | [] -> acc
      | pip :: tl -> sum_special (acc + Special_pip.cmc pip) tl
    in
    Int.max 0 t.generic
    + Int.max 0 t.white
    + Int.max 0 t.blue
    + Int.max 0 t.black
    + Int.max 0 t.red
    + Int.max 0 t.green
    + Int.max 0 t.colorless
    + Int.max 0 t.snow
    + sum_special 0 t.special_pips
  ;;

  let mana_value ?(x = 0) t = cmc t + (Int.max 0 x * Int.max 0 t.x_count)
  let has_x t = t.x_count > 0
  let phyrexian_count t = List.count t.special_pips ~f:Special_pip.is_phyrexian
  let has_phyrexian t = phyrexian_count t > 0

  let colors t =
    let base =
      List.filter all_colors ~f:(function
        | White -> t.white > 0
        | Blue -> t.blue > 0
        | Black -> t.black > 0
        | Red -> t.red > 0
        | Green -> t.green > 0)
    in
    match t.special_pips with
    | [] -> base
    | pips ->
      let special = List.concat_map pips ~f:Special_pip.colors in
      List.dedup_and_sort (base @ special) ~compare:color_compare
  ;;

  let color_identity t = Color_identity.of_list (colors t)

  let to_string t =
    if cmc t = 0 && Int.max 0 t.x_count = 0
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
       | Some n when n > Int.max_value - t.generic ->
         Or_error.error_s [%message "Generic mana cost is too large" (sym : string)]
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
        let snow_units =
          if amount = 1
          then norm :: t.snow_units
          else (
            let rec prepend k acc = if k <= 0 then acc else prepend (k - 1) (norm :: acc) in
            prepend amount t.snow_units)
        in
        { t with snow_units })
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
          let choices =
            if amount = 1
            then cs :: t.choices
            else (
              let rec prepend k acc =
                if k <= 0 then acc else prepend (k - 1) (cs :: acc)
              in
              prepend amount t.choices)
          in
          { t with choices }))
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

  let orig_white = 0
  let orig_blue = 1
  let orig_black = 2
  let orig_red = 3
  let orig_green = 4
  let orig_colorless = 5
  let orig_any = 6
  let orig_choice = 7
  let orig_snow = 8

  let prod_flex_cost = function
    | Production.Colorless -> 1
    | Fixed _ -> 2
    | Choice cs -> 20 + List.length cs
    | Any_color -> 100
  ;;

  let prod_color_mask = function
    | Production.Colorless -> 0
    | Fixed c -> color_bit c
    | Choice cs -> choice_mask cs
    | Any_color -> 0b11111
  ;;

  let prod_is_colorless = function
    | Production.Colorless -> true
    | Fixed _ | Choice _ | Any_color -> false
  ;;

  let is_phyrexian_req = function
    | Req_phyrexian _ | Req_hybrid_phyrexian _ -> true
    | _ -> false
  ;;

  let is_twobrid_req = function
    | Req_twobrid _ -> true
    | _ -> false
  ;;

  let unit_can_pay_bits ~mask ~is_colorless ~is_snow (req : pip_req) =
    match req with
    | Req_snow -> is_snow
    | Req_colorless -> is_colorless
    | Req_color c | Req_twobrid c | Req_phyrexian c -> mask land color_bit c <> 0
    | Req_hybrid (c1, c2) | Req_hybrid_phyrexian (c1, c2) ->
      mask land (color_bit c1 lor color_bit c2) <> 0
    | Req_colorless_hybrid c -> is_colorless || mask land color_bit c <> 0
  ;;

  (* Count capped supply units for matching at most [cap] specific pips. *)
  let count_supply_units ~cap ~colorless ~white ~blue ~black ~red ~green ~any ~choices ~snow_units =
    Int.min cap colorless
    + Int.min cap white
    + Int.min cap blue
    + Int.min cap black
    + Int.min cap red
    + Int.min cap green
    + List.length choices
    + Int.min cap any
    + List.length snow_units
  ;;

  (* Stable in-place insertion sort on local parallel supply arrays over [lo .. hi - 1]
     ordered by ascending [u_spend_cost]. *)
  let sort_supply_slice
        ~lo
        ~hi
        (u_mask : int array @ local)
        (u_colorless : bool array @ local)
        (u_snow : bool array @ local)
        (u_cost : int array @ local)
        (u_okind : int array @ local)
        (u_oidx : int array @ local)
    =
    for i = lo + 1 to hi - 1 do
      let km = u_mask.(i) in
      let kc = u_colorless.(i) in
      let ks = u_snow.(i) in
      let kcost = u_cost.(i) in
      let kok = u_okind.(i) in
      let koi = u_oidx.(i) in
      let rec shift j =
        if j >= lo && u_cost.(j) > kcost
        then (
          u_mask.(j + 1) <- u_mask.(j);
          u_colorless.(j + 1) <- u_colorless.(j);
          u_snow.(j + 1) <- u_snow.(j);
          u_cost.(j + 1) <- u_cost.(j);
          u_okind.(j + 1) <- u_okind.(j);
          u_oidx.(j + 1) <- u_oidx.(j);
          shift (j - 1))
        else (
          u_mask.(j + 1) <- km;
          u_colorless.(j + 1) <- kc;
          u_snow.(j + 1) <- ks;
          u_cost.(j + 1) <- kcost;
          u_okind.(j + 1) <- kok;
          u_oidx.(j + 1) <- koi)
      in
      shift (i - 1)
    done
  ;;

  (* Populate stack-allocated parallel supply arrays matching the exact unit ordering
     and tie-breaking of the reference solver. *)
  let fill_supply_units
        ~cap
        ~colorless
        ~white
        ~blue
        ~black
        ~red
        ~green
        ~any
        ~choices
        ~snow_units
        (u_mask : int array @ local)
        (u_colorless : bool array @ local)
        (u_snow : bool array @ local)
        (u_cost : int array @ local)
        (u_okind : int array @ local)
        (u_oidx : int array @ local)
    =
    let local_ pos = ref 0 in
    let local_ add_n count ~mask ~is_colorless ~spend_cost ~okind =
      let n = Int.min cap count in
      for _ = 1 to n do
        let p = !pos in
        u_mask.(p) <- mask;
        u_colorless.(p) <- is_colorless;
        u_snow.(p) <- false;
        u_cost.(p) <- spend_cost;
        u_okind.(p) <- okind;
        u_oidx.(p) <- 0;
        pos := p + 1
      done
    in
    add_n colorless ~mask:0 ~is_colorless:true ~spend_cost:1 ~okind:orig_colorless;
    add_n white ~mask:(1 lsl 0) ~is_colorless:false ~spend_cost:2 ~okind:orig_white;
    add_n blue ~mask:(1 lsl 1) ~is_colorless:false ~spend_cost:2 ~okind:orig_blue;
    add_n black ~mask:(1 lsl 2) ~is_colorless:false ~spend_cost:2 ~okind:orig_black;
    add_n red ~mask:(1 lsl 3) ~is_colorless:false ~spend_cost:2 ~okind:orig_red;
    add_n green ~mask:(1 lsl 4) ~is_colorless:false ~spend_cost:2 ~okind:orig_green;
    (* Order choices ascending by length so smaller choices are preferred on ties *)
    (match choices with
     | [] -> ()
     | _ ->
       let choice_lo = !pos in
       let rec add_choices idx = function
         | [] -> ()
         | cs :: tl ->
           let p = !pos in
           u_mask.(p) <- choice_mask cs;
           u_colorless.(p) <- false;
           u_snow.(p) <- false;
           u_cost.(p) <- 20 + List.length cs;
           u_okind.(p) <- orig_choice;
           u_oidx.(p) <- idx;
           pos := p + 1;
           add_choices (idx + 1) tl
       in
       add_choices 0 choices;
       sort_supply_slice ~lo:choice_lo ~hi:!pos u_mask u_colorless u_snow u_cost u_okind u_oidx);
    add_n any ~mask:0b11111 ~is_colorless:false ~spend_cost:100 ~okind:orig_any;
    (* Snow units carry +1000 cost so non-snow units are preserved when snow isn't required *)
    match snow_units with
    | [] -> ()
    | _ ->
      let snow_lo = !pos in
      let rec add_snow idx = function
        | [] -> ()
        | prod :: tl ->
          let p = !pos in
          u_mask.(p) <- prod_color_mask prod;
          u_colorless.(p) <- prod_is_colorless prod;
          u_snow.(p) <- true;
          u_cost.(p) <- 1000 + prod_flex_cost prod;
          u_okind.(p) <- orig_snow;
          u_oidx.(p) <- idx;
          pos := p + 1;
          add_snow (idx + 1) tl
      in
      add_snow 0 snow_units;
      sort_supply_slice ~lo:snow_lo ~hi:!pos u_mask u_colorless u_snow u_cost u_okind u_oidx
  ;;

  (* Polynomial-time exact min-cost max-flow using OxCaml stack-allocated
     forward-star arrays and a reused local SPFA ring buffer.
     Writes matched unit flags into [used_flags] and returns [twobrid_used >= 0]
     on success, or [-1] if all [m] pips cannot be satisfied. *)
  let solve_min_cost_matching_local
        ~life_pips
        ~twobrid_cap
        ~m
        ~r
        (reqs : pip_req array @ local)
        (u_mask : int array @ local)
        (u_colorless : bool array @ local)
        (u_snow : bool array @ local)
        (u_cost : int array @ local)
        (used_flags : bool array @ local)
    : int
    =
    if m = 0
    then (
      for j = 0 to r - 1 do
        used_flags.(j) <- false
      done;
      0)
    else if r + life_pips + twobrid_cap < m
    then -1
    else (
      let source = 0 in
      let right_base = 1 + m in
      let life_node = right_base + r in
      let twobrid_node = life_node + 1 in
      let sink = twobrid_node + 1 in
      let n_nodes = sink + 1 in
      let max_edges = 2 * ((m * (r + 3)) + r + 2) in
      let local_ head = Array.create_local ~len:n_nodes (-1) in
      let local_ tail = Array.create_local ~len:n_nodes (-1) in
      let local_ e_to = Array.create_local ~len:max_edges 0 in
      let local_ e_next = Array.create_local ~len:max_edges (-1) in
      let local_ e_cap = Array.create_local ~len:max_edges 0 in
      let local_ e_cost = Array.create_local ~len:max_edges 0 in
      let local_ right_sink_edge = Array.create_local ~len:r (-1) in
      let local_ edge_cnt = ref 0 in
      let local_ append_edge u ei =
        let t_u = tail.(u) in
        if t_u < 0 then head.(u) <- ei else e_next.(t_u) <- ei;
        tail.(u) <- ei
      in
      let local_ add_edge u v cap cost =
        let fwd = !edge_cnt in
        let rev = fwd + 1 in
        edge_cnt := fwd + 2;
        e_to.(fwd) <- v;
        e_next.(fwd) <- -1;
        e_cap.(fwd) <- cap;
        e_cost.(fwd) <- cost;
        append_edge u fwd;
        e_to.(rev) <- u;
        e_next.(rev) <- -1;
        e_cap.(rev) <- 0;
        e_cost.(rev) <- -cost;
        append_edge v rev;
        fwd
      in
      for i = 0 to m - 1 do
        ignore (add_edge source (1 + i) 1 0 : int)
      done;
      for i = 0 to m - 1 do
        let req = reqs.(i) in
        for j = 0 to r - 1 do
          if
            unit_can_pay_bits
              ~mask:u_mask.(j)
              ~is_colorless:u_colorless.(j)
              ~is_snow:u_snow.(j)
              req
          then ignore (add_edge (1 + i) (right_base + j) 1 0 : int)
        done;
        if life_pips > 0 && is_phyrexian_req req
        then ignore (add_edge (1 + i) life_node 1 0 : int);
        if twobrid_cap > 0 && is_twobrid_req req
        then ignore (add_edge (1 + i) twobrid_node 1 0 : int)
      done;
      for j = 0 to r - 1 do
        right_sink_edge.(j) <- add_edge (right_base + j) sink 1 u_cost.(j)
      done;
      (* Scale weights dynamically with [m] so lexicographic priority is exact for
         arbitrary cost sizes: life_pips > twobrid_generic > sum(spend_cost). *)
      let twobrid_cost = (m + 1) * 2_000 in
      let life_neg_cost = -((m + 1) * twobrid_cost * 2) in
      if life_pips > 0 then ignore (add_edge life_node sink life_pips life_neg_cost : int);
      let twobrid_sink_edge =
        if twobrid_cap > 0 then add_edge twobrid_node sink twobrid_cap twobrid_cost else -1
      in
      let inf = 1_000_000_000_000_000 in
      let q_cap = n_nodes + 1 in
      let local_ dist = Array.create_local ~len:n_nodes inf in
      let local_ parent_v = Array.create_local ~len:n_nodes (-1) in
      let local_ parent_e = Array.create_local ~len:n_nodes (-1) in
      let local_ in_queue = Array.create_local ~len:n_nodes false in
      let local_ spfa_q = Array.create_local ~len:q_cap 0 in
      let local_ total_flow = ref 0 in
      let local_ continue = ref true in
      while !continue && !total_flow < m do
        for k = 0 to n_nodes - 1 do
          dist.(k) <- inf;
          parent_v.(k) <- -1;
          parent_e.(k) <- -1;
          in_queue.(k) <- false
        done;
        dist.(source) <- 0;
        spfa_q.(0) <- source;
        in_queue.(source) <- true;
        let local_ q_head = ref 0 in
        let local_ q_tail = ref 1 in
        while !q_head <> !q_tail do
          let h = !q_head in
          let u = spfa_q.(h) in
          let next_h = h + 1 in
          q_head := if next_h = q_cap then 0 else next_h;
          in_queue.(u) <- false;
          let du = dist.(u) in
          let rec relax ei =
            if ei >= 0
            then (
              if e_cap.(ei) > 0
              then (
                let v = e_to.(ei) in
                let cand = du + e_cost.(ei) in
                if cand < dist.(v)
                then (
                  dist.(v) <- cand;
                  parent_v.(v) <- u;
                  parent_e.(v) <- ei;
                  if not in_queue.(v)
                  then (
                    let t_q = !q_tail in
                    spfa_q.(t_q) <- v;
                    let next_t = t_q + 1 in
                    q_tail := if next_t = q_cap then 0 else next_t;
                    in_queue.(v) <- true)));
              relax e_next.(ei))
          in
          relax head.(u)
        done;
        if dist.(sink) >= inf
        then continue := false
        else (
          let rec augment cur =
            if cur <> source
            then (
              let prev = parent_v.(cur) in
              let ei = parent_e.(cur) in
              e_cap.(ei) <- e_cap.(ei) - 1;
              let rev = ei lxor 1 in
              e_cap.(rev) <- e_cap.(rev) + 1;
              augment prev)
          in
          augment sink;
          total_flow := !total_flow + 1)
      done;
      if !total_flow < m
      then -1
      else (
        for j = 0 to r - 1 do
          used_flags.(j) <- e_cap.(right_sink_edge.(j)) = 0
        done;
        if twobrid_sink_edge < 0 then 0 else twobrid_cap - e_cap.(twobrid_sink_edge)))
  ;;

  let pay_generic_from
        ~amount
        ~white
        ~blue
        ~black
        ~red
        ~green
        ~colorless
        ~any
        ~choices
        ~snow_units
    : t option
    =
    if amount <= 0
    then
      Some { white; blue; black; red; green; colorless; any; choices; snow_units }
    else (
      let total_avail =
        white
        + blue
        + black
        + red
        + green
        + colorless
        + any
        + List.length choices
        + List.length snow_units
      in
      if total_avail < amount
      then None
      else (
        let local_ rem = ref amount in
        let local_ take avail =
          let used = Int.min !rem avail in
          rem := !rem - used;
          avail - used
        in
        let colorless = take colorless in
        let white, blue, black, red, green =
          if !rem = 0
          then white, blue, black, red, green
          else (
            (* Stable descending sort of the 5 fixed color counts on the stack *)
            let local_ order = Array.create_local ~len:5 0 in
            let local_ counts = Array.create_local ~len:5 0 in
            order.(0) <- 0;
            order.(1) <- 1;
            order.(2) <- 2;
            order.(3) <- 3;
            order.(4) <- 4;
            counts.(0) <- white;
            counts.(1) <- blue;
            counts.(2) <- black;
            counts.(3) <- red;
            counts.(4) <- green;
            for i = 1 to 4 do
              let key_idx = order.(i) in
              let key_cnt = counts.(key_idx) in
              let rec shift j =
                if j >= 0 && counts.(order.(j)) < key_cnt
                then (
                  order.(j + 1) <- order.(j);
                  shift (j - 1))
                else order.(j + 1) <- key_idx
              in
              shift (i - 1)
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
          if !rem = 0 || List.is_empty choices
          then choices
          else (
            let sorted_choices =
              List.sort choices ~compare:(fun a b ->
                Int.compare (List.length a) (List.length b))
            in
            let choices_used = Int.min !rem (List.length sorted_choices) in
            rem := !rem - choices_used;
            List.drop sorted_choices choices_used)
        in
        let any = if !rem = 0 then any else take any in
        let snow_units =
          if !rem = 0 || List.is_empty snow_units
          then snow_units
          else (
            let sorted_snow =
              List.sort snow_units ~compare:(fun a b ->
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
        else None))
  ;;

  let remove_matched_and_pay_generic
        ~generic_amount
        (pool : t)
        ~r
        (u_okind : int array @ local)
        (u_oidx : int array @ local)
        (used_flags : bool array @ local)
    : t option
    =
    let local_ white = ref pool.white in
    let local_ blue = ref pool.blue in
    let local_ black = ref pool.black in
    let local_ red = ref pool.red in
    let local_ green = ref pool.green in
    let local_ colorless = ref pool.colorless in
    let local_ any = ref pool.any in
    let local_ has_choice_used = ref false in
    let local_ has_snow_used = ref false in
    let choice_len = List.length pool.choices in
    let snow_len = List.length pool.snow_units in
    let local_ used_choices = Array.create_local ~len:choice_len false in
    let local_ used_snow = Array.create_local ~len:snow_len false in
    for j = 0 to r - 1 do
      if used_flags.(j)
      then (
        let ok = u_okind.(j) in
        if ok = orig_white
        then white := !white - 1
        else if ok = orig_blue
        then blue := !blue - 1
        else if ok = orig_black
        then black := !black - 1
        else if ok = orig_red
        then red := !red - 1
        else if ok = orig_green
        then green := !green - 1
        else if ok = orig_colorless
        then colorless := !colorless - 1
        else if ok = orig_any
        then any := !any - 1
        else if ok = orig_choice
        then (
          has_choice_used := true;
          used_choices.(u_oidx.(j)) <- true)
        else (
          has_snow_used := true;
          used_snow.(u_oidx.(j)) <- true))
    done;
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
    pay_generic_from
      ~amount:generic_amount
      ~white:!white
      ~blue:!blue
      ~black:!black
      ~red:!red
      ~green:!green
      ~colorless:!colorless
      ~any:!any
      ~choices
      ~snow_units
  ;;

  let safe_base_generic_int ~total_avail ~x_val (cost : Cost.t) =
    let x_count = Int.max 0 cost.x_count in
    let generic = Int.max 0 cost.generic in
    if x_val > 0 && x_count > 0 && x_val > total_avail / x_count
    then -1
    else (
      let x_generic = x_val * x_count in
      if generic > total_avail - x_generic then -1 else generic + x_generic)
  ;;

  let pay_detailed_full ?(x = 0) ?(life_budget = 0) t (cost : Cost.t)
    : Payment_result.t option
    =
    let x_val = Int.max 0 x in
    let life_budget = Int.max 0 life_budget in
    let total_avail = total t in
    let base_generic = safe_base_generic_int ~total_avail ~x_val cost in
    if base_generic < 0
    then None
    else (
      let req_colorless = Int.max 0 cost.colorless in
      let req_snow = Int.max 0 cost.snow in
      let req_white = Int.max 0 cost.white in
      let req_blue = Int.max 0 cost.blue in
      let req_black = Int.max 0 cost.black in
      let req_red = Int.max 0 cost.red in
      let req_green = Int.max 0 cost.green in
      let m =
        req_colorless
        + req_snow
        + req_white
        + req_blue
        + req_black
        + req_red
        + req_green
        + List.length cost.special_pips
      in
      let local_ reqs = Array.create_local ~len:m (Req_color White) in
      let local_ pos = ref 0 in
      let local_ fill_n n req =
        for _ = 1 to n do
          let p = !pos in
          reqs.(p) <- req;
          pos := p + 1
        done
      in
      fill_n req_colorless Req_colorless;
      fill_n req_snow Req_snow;
      fill_n req_white (Req_color White);
      fill_n req_blue (Req_color Blue);
      fill_n req_black (Req_color Black);
      fill_n req_red (Req_color Red);
      fill_n req_green (Req_color Green);
      let local_ phy_count = ref 0 in
      let local_ twobrid_count = ref 0 in
      List.iter cost.special_pips ~f:(function
        | Special_pip.Hybrid (a, b) ->
          let p = !pos in
          reqs.(p) <- Req_hybrid (a, b);
          pos := p + 1
        | Colorless_hybrid c ->
          let p = !pos in
          reqs.(p) <- Req_colorless_hybrid c;
          pos := p + 1
        | Two_brid c ->
          twobrid_count := !twobrid_count + 1;
          let p = !pos in
          reqs.(p) <- Req_twobrid c;
          pos := p + 1
        | Phyrexian c ->
          phy_count := !phy_count + 1;
          let p = !pos in
          reqs.(p) <- Req_phyrexian c;
          pos := p + 1
        | Hybrid_phyrexian (a, b) ->
          phy_count := !phy_count + 1;
          let p = !pos in
          reqs.(p) <- Req_hybrid_phyrexian (a, b);
          pos := p + 1);
      let slack = total_avail - m - base_generic in
      let max_life_pips = Int.min !phy_count (life_budget / 2) in
      let min_life_pips = Int.max 0 (-slack) in
      if min_life_pips > max_life_pips
      then None
      else (
        let r =
          count_supply_units
            ~cap:m
            ~colorless:t.colorless
            ~white:t.white
            ~blue:t.blue
            ~black:t.black
            ~red:t.red
            ~green:t.green
            ~any:t.any
            ~choices:t.choices
            ~snow_units:t.snow_units
        in
        let local_ u_mask = Array.create_local ~len:r 0 in
        let local_ u_colorless = Array.create_local ~len:r false in
        let local_ u_snow = Array.create_local ~len:r false in
        let local_ u_cost = Array.create_local ~len:r 0 in
        let local_ u_okind = Array.create_local ~len:r 0 in
        let local_ u_oidx = Array.create_local ~len:r 0 in
        let local_ used_flags = Array.create_local ~len:r false in
        fill_supply_units
          ~cap:m
          ~colorless:t.colorless
          ~white:t.white
          ~blue:t.blue
          ~black:t.black
          ~red:t.red
          ~green:t.green
          ~any:t.any
          ~choices:t.choices
          ~snow_units:t.snow_units
          u_mask
          u_colorless
          u_snow
          u_cost
          u_okind
          u_oidx;
        let twobrid_total = !twobrid_count in
        let rec try_life l =
          if l > max_life_pips
          then None
          else (
            let twobrid_cap = Int.min twobrid_total (slack + l) in
            let twobrid_generic_used =
              solve_min_cost_matching_local
                ~life_pips:l
                ~twobrid_cap
                ~m
                ~r
                reqs
                u_mask
                u_colorless
                u_snow
                u_cost
                used_flags
            in
            if twobrid_generic_used < 0
            then try_life (l + 1)
            else (
              let total_generic = base_generic + (2 * twobrid_generic_used) in
              match
                remove_matched_and_pay_generic
                  ~generic_amount:total_generic
                  t
                  ~r
                  u_okind
                  u_oidx
                  used_flags
              with
              | None -> try_life (l + 1)
              | Some remaining ->
                Some
                  { Payment_result.remaining
                  ; life_paid = 2 * l
                  ; x_value = x_val
                  }))
        in
        (try_life min_life_pips) [@nontail]))
  ;;

  let rec remove_at_index idx = function
    | [] -> []
    | _ :: tl when idx = 0 -> tl
    | x :: tl -> x :: remove_at_index (idx - 1) tl
  ;;

  (* Remove the single best matching choice (minimal length, earliest index on tie)
     for color [col], preserving exact order of all remaining choices. *)
  let remove_best_choice_for_color (choices : Color.t list list) (col : Color.t)
    : Color.t list list option
    =
    let rec scan idx best_idx best_len = function
      | [] -> best_idx
      | cs :: tl ->
        let len = List.length cs in
        if len < best_len && color_mem cs col
        then scan (idx + 1) idx len tl
        else scan (idx + 1) best_idx best_len tl
    in
    let target = scan 0 (-1) Int.max_value choices in
    if target < 0 then None else Some (remove_at_index target choices)
  ;;

  (* Zero-heap-allocation Kuhn bipartite matching on OxCaml stack-allocated arrays
     to check whether at least [total_deficits - any] colored deficits can be matched
     to distinct [choices] entries. *)
  let can_match_deficits_plain
        ~dw
        ~du
        ~db
        ~dr
        ~dg
        ~total_deficits
        ~any
        (choices : Color.t list list)
    =
    let need = total_deficits - any in
    if need <= 0
    then true
    else (
      let n_choices = List.length choices in
      if n_choices < need
      then false
      else (
        let local_ choice_masks = Array.create_local ~len:n_choices 0 in
        let rec fill_choices idx = function
          | [] -> ()
          | cs :: tl ->
            choice_masks.(idx) <- choice_mask cs;
            fill_choices (idx + 1) tl
        in
        fill_choices 0 choices;
        let local_ deficit_bits = Array.create_local ~len:total_deficits 0 in
        let rec put p n bit =
          if n <= 0
          then p
          else (
            deficit_bits.(p) <- bit;
            put (p + 1) (n - 1) bit)
        in
        let p = put 0 dw (1 lsl 0) in
        let p = put p du (1 lsl 1) in
        let p = put p db (1 lsl 2) in
        let p = put p dr (1 lsl 3) in
        ignore (put p dg (1 lsl 4) : int);
        let local_ match_choice = Array.create_local ~len:n_choices (-1) in
        let local_ seen = Array.create_local ~len:n_choices 0 in
        let rec try_kuhn ~stamp d =
          let bit = deficit_bits.(d) in
          let rec loop c =
            if c >= n_choices
            then false
            else if choice_masks.(c) land bit <> 0 && seen.(c) <> stamp
            then (
              seen.(c) <- stamp;
              let prev = match_choice.(c) in
              if prev < 0 || try_kuhn ~stamp prev
              then (
                match_choice.(c) <- d;
                true)
              else loop (c + 1))
            else loop (c + 1)
          in
          (loop 0) [@nontail]
        in
        let rec run d matched =
          if matched >= need
          then true
          else if matched + (total_deficits - d) < need
          then false
          else if d >= total_deficits
          then false
          else (
            let matched = if try_kuhn ~stamp:(d + 1) d then matched + 1 else matched in
            run (d + 1) matched)
        in
        (run 0 0) [@nontail]))
  ;;

  (* Fast path for plain costs (no snow, no special pips, no snow units) returning only
     the remaining pool without allocating an intermediate [Pool.t] or [Payment_result.t].
     Mathematically identical to [pay_detailed_full]:
     - Non-snow Fixed units can only pay their own color and have cost 2 < Choice (22+) < Any (100),
       so consuming min(t.color, cost.color) is always uniquely optimal.
     - Remaining deficits are paid by Choice (min length) before Any_color. *)
  let pay_plain_remaining ~total_avail ~base_generic (t : t) (cost : Cost.t) : t option =
    let req_colorless = Int.max 0 cost.colorless in
    let req_white = Int.max 0 cost.white in
    let req_blue = Int.max 0 cost.blue in
    let req_black = Int.max 0 cost.black in
    let req_red = Int.max 0 cost.red in
    let req_green = Int.max 0 cost.green in
    let spec_needed =
      req_colorless + req_white + req_blue + req_black + req_red + req_green
    in
    if spec_needed > total_avail - base_generic || t.colorless < req_colorless
    then None
    else (
      let colorless = t.colorless - req_colorless in
      let white, dw =
        if t.white >= req_white then t.white - req_white, 0 else 0, req_white - t.white
      in
      let blue, du =
        if t.blue >= req_blue then t.blue - req_blue, 0 else 0, req_blue - t.blue
      in
      let black, db =
        if t.black >= req_black then t.black - req_black, 0 else 0, req_black - t.black
      in
      let red, dr =
        if t.red >= req_red then t.red - req_red, 0 else 0, req_red - t.red
      in
      let green, dg =
        if t.green >= req_green then t.green - req_green, 0 else 0, req_green - t.green
      in
      let total_deficits = dw + du + db + dr + dg in
      if total_deficits = 0
      then
        pay_generic_from
          ~amount:base_generic
          ~white
          ~blue
          ~black
          ~red
          ~green
          ~colorless
          ~any:t.any
          ~choices:t.choices
          ~snow_units:[]
      else if List.is_empty t.choices
      then
        if t.any < total_deficits
        then None
        else
          pay_generic_from
            ~amount:base_generic
            ~white
            ~blue
            ~black
            ~red
            ~green
            ~colorless
            ~any:(t.any - total_deficits)
            ~choices:[]
            ~snow_units:[]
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
          pay_generic_from
            ~amount:base_generic
            ~white
            ~blue
            ~black
            ~red
            ~green
            ~colorless
            ~any:t.any
            ~choices
            ~snow_units:[]
        | None ->
          if t.any < 1
          then None
          else
            pay_generic_from
              ~amount:base_generic
              ~white
              ~blue
              ~black
              ~red
              ~green
              ~colorless
              ~any:(t.any - 1)
              ~choices:t.choices
              ~snow_units:[])
      else (
        let choice_len = List.length t.choices in
        if
          choice_len + t.any < total_deficits
          || not
               (can_match_deficits_plain
                  ~dw
                  ~du
                  ~db
                  ~dr
                  ~dg
                  ~total_deficits
                  ~any:t.any
                  t.choices)
        then None
        else (
          (* Reduced bipartite matching on the OxCaml stack over ONLY the remaining
             deficits vs choices + any *)
          let local_ reqs = Array.create_local ~len:total_deficits (Req_color White) in
          let local_ pos = ref 0 in
          let local_ fill n col =
            for _ = 1 to n do
              let p = !pos in
              reqs.(p) <- Req_color col;
              pos := p + 1
            done
          in
          fill dw Color.White;
          fill du Color.Blue;
          fill db Color.Black;
          fill dr Color.Red;
          fill dg Color.Green;
          let r = choice_len + Int.min total_deficits t.any in
          let local_ u_mask = Array.create_local ~len:r 0 in
          let local_ u_colorless = Array.create_local ~len:r false in
          let local_ u_snow = Array.create_local ~len:r false in
          let local_ u_cost = Array.create_local ~len:r 0 in
          let local_ u_okind = Array.create_local ~len:r 0 in
          let local_ u_oidx = Array.create_local ~len:r 0 in
          let local_ used_flags = Array.create_local ~len:r false in
          fill_supply_units
            ~cap:total_deficits
            ~colorless:0
            ~white:0
            ~blue:0
            ~black:0
            ~red:0
            ~green:0
            ~any:t.any
            ~choices:t.choices
            ~snow_units:[]
            u_mask
            u_colorless
            u_snow
            u_cost
            u_okind
            u_oidx;
          let res =
            solve_min_cost_matching_local
              ~life_pips:0
              ~twobrid_cap:0
              ~m:total_deficits
              ~r
              reqs
              u_mask
              u_colorless
              u_snow
              u_cost
              used_flags
          in
          if res < 0
          then None
          else (
            let local_ any_rem = ref t.any in
            let local_ has_choice_used = ref false in
            let local_ used_choices = Array.create_local ~len:choice_len false in
            for j = 0 to r - 1 do
              if used_flags.(j)
              then (
                if u_okind.(j) = orig_any
                then any_rem := !any_rem - 1
                else (
                  has_choice_used := true;
                  used_choices.(u_oidx.(j)) <- true))
            done;
            let choices =
              if not !has_choice_used
              then t.choices
              else List.filteri t.choices ~f:(fun idx _ -> not used_choices.(idx))
            in
            pay_generic_from
              ~amount:base_generic
              ~white
              ~blue
              ~black
              ~red
              ~green
              ~colorless
              ~any:!any_rem
              ~choices
              ~snow_units:[]))))
  ;;

  let pay_detailed_plain ~x_val ~total_avail ~base_generic (t : t) (cost : Cost.t)
    : Payment_result.t option
    =
    match pay_plain_remaining ~total_avail ~base_generic t cost with
    | None -> None
    | Some remaining ->
      Some { Payment_result.remaining; life_paid = 0; x_value = x_val }
  ;;

  let pay_detailed ?(x = 0) ?(life_budget = 0) t (cost : Cost.t) : Payment_result.t option =
    let x_val = Int.max 0 x in
    let total_avail = total t in
    let base_generic = safe_base_generic_int ~total_avail ~x_val cost in
    if base_generic < 0
    then None
    else if
      Int.max 0 cost.snow = 0
      && List.is_empty cost.special_pips
      && List.is_empty t.snow_units
    then pay_detailed_plain ~x_val ~total_avail ~base_generic t cost
    else pay_detailed_full ~x:x_val ~life_budget t cost
  ;;

  let pay ?(x = 0) ?(life_budget = 0) t (cost : Cost.t) : t option =
    let x_val = Int.max 0 x in
    let total_avail = total t in
    let base_generic = safe_base_generic_int ~total_avail ~x_val cost in
    if base_generic < 0
    then None
    else if
      Int.max 0 cost.snow = 0
      && List.is_empty cost.special_pips
      && List.is_empty t.snow_units
    then pay_plain_remaining ~total_avail ~base_generic t cost
    else
      match pay_detailed_full ~x:x_val ~life_budget t cost with
      | None -> None
      | Some r -> Some r.remaining
  ;;

  let rec choice_list_has_color (choices : Color.t list list) (col : Color.t) =
    match choices with
    | [] -> false
    | cs :: tl -> color_mem cs col || choice_list_has_color tl col
  ;;

  let can_pay ?(x = 0) ?(life_budget = 0) t (cost : Cost.t) =
    let x_val = Int.max 0 x in
    let total_avail = total t in
    let base_generic = safe_base_generic_int ~total_avail ~x_val cost in
    if base_generic < 0
    then false
    else if
      Int.max 0 cost.snow = 0
      && List.is_empty cost.special_pips
      && List.is_empty t.snow_units
    then (
      let req_colorless = Int.max 0 cost.colorless in
      let req_white = Int.max 0 cost.white in
      let req_blue = Int.max 0 cost.blue in
      let req_black = Int.max 0 cost.black in
      let req_red = Int.max 0 cost.red in
      let req_green = Int.max 0 cost.green in
      let spec_needed =
        req_colorless + req_white + req_blue + req_black + req_red + req_green
      in
      if spec_needed > total_avail - base_generic || t.colorless < req_colorless
      then false
      else (
        let dw = Int.max 0 (req_white - t.white) in
        let du = Int.max 0 (req_blue - t.blue) in
        let db = Int.max 0 (req_black - t.black) in
        let dr = Int.max 0 (req_red - t.red) in
        let dg = Int.max 0 (req_green - t.green) in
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
          choice_list_has_color t.choices col
        else
          can_match_deficits_plain
            ~dw
            ~du
            ~db
            ~dr
            ~dg
            ~total_deficits
            ~any:t.any
            t.choices))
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

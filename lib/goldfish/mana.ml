(** Mana colors, spell mana costs, mana production, and mana pools. *)

open! Core

module Color = struct
  module T = struct
    type t =
      | White
      | Blue
      | Black
      | Red
      | Green
    [@@deriving sexp, compare, equal, hash, enumerate]
  end

  include T
  include Comparable.Make (T)
  include Hashable.Make (T)

  let to_char = function
    | White -> 'W'
    | Blue -> 'U'
    | Black -> 'B'
    | Red -> 'R'
    | Green -> 'G'

  let to_string = function
    | White -> "White"
    | Blue -> "Blue"
    | Black -> "Black"
    | Red -> "Red"
    | Green -> "Green"

  let of_char = function
    | 'W' | 'w' -> Some White
    | 'U' | 'u' -> Some Blue
    | 'B' | 'b' -> Some Black
    | 'R' | 'r' -> Some Red
    | 'G' | 'g' -> Some Green
    | _ -> None
end

module Production = struct
  type t =
    | Fixed of Color.t
    | Colorless
    | Any_color
    | Choice of Color.t list
  [@@deriving sexp, compare, equal]

  let to_string = function
    | Fixed c -> Char.to_string (Color.to_char c)
    | Colorless -> "C"
    | Any_color -> "Any"
    | Choice cs ->
        List.map cs ~f:(fun c -> Char.to_string (Color.to_char c))
        |> String.concat ~sep:"/"
end

module Cost = struct
  type t = {
    generic : int;
    white : int;
    blue : int;
    black : int;
    red : int;
    green : int;
    colorless : int;
  }
  [@@deriving sexp, compare, equal]

  let zero =
    { generic = 0; white = 0; blue = 0; black = 0; red = 0; green = 0; colorless = 0 }

  let add_generic t n = { t with generic = t.generic + Int.max 0 n }

  let cmc t =
    t.generic + t.white + t.blue + t.black + t.red + t.green + t.colorless

  let colors t =
    List.filter Color.all ~f:(function
      | White -> t.white > 0
      | Blue -> t.blue > 0
      | Black -> t.black > 0
      | Red -> t.red > 0
      | Green -> t.green > 0)

  let to_string t =
    if cmc t = 0 then "{0}"
    else
      let buf = Buffer.create 16 in
      let add_pips ch n =
        for _ = 1 to n do
          Buffer.add_char buf '{';
          Buffer.add_char buf ch;
          Buffer.add_char buf '}'
        done
      in
      if t.generic > 0 then bprintf buf "{%d}" t.generic;
      add_pips 'C' t.colorless;
      add_pips 'W' t.white;
      add_pips 'U' t.blue;
      add_pips 'B' t.black;
      add_pips 'R' t.red;
      add_pips 'G' t.green;
      Buffer.contents buf

  let add_symbol t sym =
    match String.uppercase (String.strip sym) with
    | "" -> Ok t
    | "W" -> Ok { t with white = t.white + 1 }
    | "U" -> Ok { t with blue = t.blue + 1 }
    | "B" -> Ok { t with black = t.black + 1 }
    | "R" -> Ok { t with red = t.red + 1 }
    | "G" -> Ok { t with green = t.green + 1 }
    | "C" -> Ok { t with colorless = t.colorless + 1 }
    | "X" -> Ok t
    | s -> (
        match Int.of_string_opt s with
        | Some n when n >= 0 -> Ok { t with generic = t.generic + n }
        | _ -> Or_error.error_s [%message "Invalid mana symbol" (sym : string)])

  let of_string s =
    let s = String.strip s in
    if String.is_empty s then Ok zero
    else if String.mem s '{' then
      let len = String.length s in
      let rec loop i cost =
        if i >= len then Ok cost
        else if Char.is_whitespace s.[i] then loop (i + 1) cost
        else if Char.equal s.[i] '{' then
          match String.index_from s (i + 1) '}' with
          | None -> Or_error.error_s [%message "Unclosed '{' in mana cost" (s : string)]
          | Some j ->
              let sym = String.sub s ~pos:(i + 1) ~len:(j - i - 1) in
              Or_error.bind (add_symbol cost sym) ~f:(fun next -> loop (j + 1) next)
        else
          Or_error.error_s
            [%message "Unexpected character in mana cost" ~char:(s.[i] : char) (s : string)]
      in
      loop 0 zero
    else
      let len = String.length s in
      let rec loop i cost =
        if i >= len then Ok cost
        else
          let ch = s.[i] in
          if Char.is_digit ch then (
            let j = ref (i + 1) in
            while !j < len && Char.is_digit s.[!j] do
              Int.incr j
            done;
            let num = String.sub s ~pos:i ~len:(!j - i) in
            Or_error.bind (add_symbol cost num) ~f:(fun next -> loop !j next))
          else if Char.is_whitespace ch then loop (i + 1) cost
          else
            Or_error.bind
              (add_symbol cost (Char.to_string ch))
              ~f:(fun next -> loop (i + 1) next)
      in
      loop 0 zero

  let of_string_exn s = Or_error.ok_exn (of_string s)
end

module Pool = struct
  type t = {
    white : int;
    blue : int;
    black : int;
    red : int;
    green : int;
    colorless : int;
    any : int;
    choices : Color.t list list;
  }
  [@@deriving sexp, compare, equal]

  let empty =
    {
      white = 0;
      blue = 0;
      black = 0;
      red = 0;
      green = 0;
      colorless = 0;
      any = 0;
      choices = [];
    }

  let total t =
    t.white + t.blue + t.black + t.red + t.green + t.colorless + t.any
    + List.length t.choices

  let add ?(amount = 1) (production : Production.t) t =
    if amount <= 0 then t
    else
      match production with
      | Fixed White -> { t with white = t.white + amount }
      | Fixed Blue -> { t with blue = t.blue + amount }
      | Fixed Black -> { t with black = t.black + amount }
      | Fixed Red -> { t with red = t.red + amount }
      | Fixed Green -> { t with green = t.green + amount }
      | Colorless -> { t with colorless = t.colorless + amount }
      | Any_color -> { t with any = t.any + amount }
      | Choice [] -> { t with colorless = t.colorless + amount }
      | Choice [ White ] -> { t with white = t.white + amount }
      | Choice [ Blue ] -> { t with blue = t.blue + amount }
      | Choice [ Black ] -> { t with black = t.black + amount }
      | Choice [ Red ] -> { t with red = t.red + amount }
      | Choice [ Green ] -> { t with green = t.green + amount }
      | Choice cs ->
          let added = List.init amount ~f:(fun _ -> cs) in
          { t with choices = added @ t.choices }

  let merge a b =
    {
      white = a.white + b.white;
      blue = a.blue + b.blue;
      black = a.black + b.black;
      red = a.red + b.red;
      green = a.green + b.green;
      colorless = a.colorless + b.colorless;
      any = a.any + b.any;
      choices = a.choices @ b.choices;
    }

  let match_deficits deficits choices any_count =
    let sorted_choices =
      List.sort choices ~compare:(fun a b -> Int.compare (List.length a) (List.length b))
    in
    let rec solve reqs avail_choices avail_any =
      match reqs with
      | [] -> Some (avail_choices, avail_any)
      | col :: rest ->
          let rec try_choices prefix = function
            | [] ->
                if avail_any > 0 then solve rest avail_choices (avail_any - 1)
                else None
            | ch :: tl ->
                if List.mem ch col ~equal:Color.equal then (
                  let remaining = List.rev_append prefix tl in
                  match solve rest remaining avail_any with
                  | Some _ as ok -> ok
                  | None -> try_choices (ch :: prefix) tl)
                else try_choices (ch :: prefix) tl
          in
          try_choices [] avail_choices
    in
    solve deficits sorted_choices any_count

  let pay_generic amount t =
    if amount <= 0 then Some t
    else if total t < amount then None
    else
      let rem = ref amount in
      let take avail =
        let used = Int.min !rem avail in
        rem := !rem - used;
        avail - used
      in
      let colorless = take t.colorless in
      let counts =
        [|
          (Color.White, t.white);
          (Color.Blue, t.blue);
          (Color.Black, t.black);
          (Color.Red, t.red);
          (Color.Green, t.green);
        |]
      in
      Array.sort counts ~compare:(fun (_, a) (_, b) -> Int.compare b a);
      let remaining_by_color = Color.Table.create () in
      Array.iter counts ~f:(fun (col, cnt) ->
          Hashtbl.set remaining_by_color ~key:col ~data:(take cnt));
      let get_fixed col = Hashtbl.find_exn remaining_by_color col in
      let sorted_choices =
        List.sort t.choices ~compare:(fun a b -> Int.compare (List.length a) (List.length b))
      in
      let choices_used = Int.min !rem (List.length sorted_choices) in
      rem := !rem - choices_used;
      let choices = List.drop sorted_choices choices_used in
      let any = take t.any in
      if !rem = 0 then
        Some
          {
            white = get_fixed White;
            blue = get_fixed Blue;
            black = get_fixed Black;
            red = get_fixed Red;
            green = get_fixed Green;
            colorless;
            any;
            choices;
          }
      else None

  let pay t (cost : Cost.t) =
    if total t < Cost.cmc cost || t.colorless < cost.colorless then None
    else
      let colorless = t.colorless - cost.colorless in
      let pay_color avail req =
        if avail >= req then (avail - req, 0) else (0, req - avail)
      in
      let white, dw = pay_color t.white cost.white in
      let blue, du = pay_color t.blue cost.blue in
      let black, db = pay_color t.black cost.black in
      let red, dr = pay_color t.red cost.red in
      let green, dg = pay_color t.green cost.green in
      let deficits =
        List.concat
          [
            List.init dw ~f:(fun _ -> Color.White);
            List.init du ~f:(fun _ -> Color.Blue);
            List.init db ~f:(fun _ -> Color.Black);
            List.init dr ~f:(fun _ -> Color.Red);
            List.init dg ~f:(fun _ -> Color.Green);
          ]
      in
      match match_deficits deficits t.choices t.any with
      | None -> None
      | Some (choices, any) ->
          let after_colored =
            { white; blue; black; red; green; colorless; any; choices }
          in
          pay_generic cost.generic after_colored

  let can_pay t cost = Option.is_some (pay t cost)

  let to_string t =
    let parts =
      List.filter_opt
        [
          Option.some_if (t.white > 0) (sprintf "%dW" t.white);
          Option.some_if (t.blue > 0) (sprintf "%dU" t.blue);
          Option.some_if (t.black > 0) (sprintf "%dB" t.black);
          Option.some_if (t.red > 0) (sprintf "%dR" t.red);
          Option.some_if (t.green > 0) (sprintf "%dG" t.green);
          Option.some_if (t.colorless > 0) (sprintf "%dC" t.colorless);
          Option.some_if (t.any > 0) (sprintf "%dAny" t.any);
          Option.some_if
            (not (List.is_empty t.choices))
            (sprintf "%dFlex" (List.length t.choices));
        ]
    in
    if List.is_empty parts then "0" else String.concat parts ~sep:" "
end

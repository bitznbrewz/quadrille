(** Monte Carlo simulation engine with reproducible per-game seeding,
    custom goal predicates, and optional OCaml 5 Domain parallelism. *)

open! Core

module Combo_zone = struct
  type t =
    | In_hand_or_play
    | On_battlefield
  [@@deriving sexp, compare, equal]

  let of_poly = function
    | `In_hand_or_play -> In_hand_or_play
    | `On_battlefield -> On_battlefield
end

type goal_predicate = {
  name : string;
  check : Game_state.t -> bool @@ portable;
}

(* Registry mapping combo goal closures to their card-name slots for
   combo-aware tutoring. Strictly main-domain / mutex-protected and
   non-portable: OxCaml's mode checker statically guarantees that worker
   domains spawned via [Stdlib.Domain.Safe.spawn] can never access it. *)
let combo_registry_mutex = Stdlib.Mutex.create ()

let combo_registry :
    (Game_state.t -> bool, string list list) Stdlib.Ephemeron.K1.Bucket.t =
  Stdlib.Ephemeron.K1.Bucket.make ()

let register_combo_slots ~(check : Game_state.t -> bool) ~slots =
  if not (List.is_empty slots) then
    Stdlib.Mutex.protect combo_registry_mutex (fun () ->
        Stdlib.Ephemeron.K1.Bucket.add combo_registry check slots)

let combo_slots_of_goal (g : goal_predicate) : string list list =
  Stdlib.Mutex.protect combo_registry_mutex (fun () ->
      Stdlib.Ephemeron.K1.Bucket.find combo_registry g.check
      |> Option.value ~default:[])

let normalize_slot_key slot =
  List.map slot ~f:(fun s -> String.lowercase (Card.front_face_name s))

let priority_tutor_targets_of_goals (goals : goal_predicate list) :
    string list list =
  let seen = ref [] in
  List.concat_map goals ~f:combo_slots_of_goal
  |> List.filter ~f:(fun slot ->
         let key = normalize_slot_key slot in
         if List.mem !seen key ~equal:[%equal: string list] then false
         else (
           seen := key :: !seen;
           true))

type config = {
  num_games : int;
  turn_limit : int;
  base_seed : int;
  starting_life : int;
  free_first_mulligan : bool;
  max_mulligans : int;
  draw_on_turn_one : bool;
  domains : int;
  goals : goal_predicate list;
}

let default_config =
  {
    num_games = 1000;
    turn_limit = 8;
    base_seed = 42;
    starting_life = 40;
    free_first_mulligan = true;
    max_mulligans = 4;
    draw_on_turn_one = true;
    domains = 1;
    goals = [];
  }

(* === Built-in goal predicates === *)

let goal_commander_cast : goal_predicate =
  {
    name = "commander-cast";
    check =
      (fun st ->
        let pid = st.Game_state.active_player in
        Game_state.commander_on_battlefield st pid
        || (Game_state.player st pid).commander_casts > 0);
  }

let goal_mana_threshold n : goal_predicate =
  {
    name = sprintf "mana>=%d" n;
    check =
      (fun st ->
        Game_state.total_mana_capacity st st.Game_state.active_player >= n);
  }

let count_player_lands (st : Game_state.t) pid =
  let rec loop acc = function
    | [] -> acc
    | (perm : Game_state.Permanent.t) :: tl ->
        if
          Game_state.Player_id.equal perm.controller pid
          && Card.is_land perm.card
        then loop (acc + 1) tl
        else loop acc tl
  in
  loop 0 st.battlefield

let count_player_permanents (st : Game_state.t) pid =
  let rec loop acc = function
    | [] -> acc
    | (perm : Game_state.Permanent.t) :: tl ->
        if Game_state.Player_id.equal perm.controller pid then
          loop (acc + 1) tl
        else loop acc tl
  in
  loop 0 st.battlefield

let goal_lands_threshold n : goal_predicate =
  {
    name = sprintf "lands>=%d" n;
    check = (fun st -> count_player_lands st st.Game_state.active_player >= n);
  }

let goal_hand_size n : goal_predicate =
  {
    name = sprintf "hand>=%d" n;
    check =
      (fun st ->
        List.length (Game_state.active_player_state st).hand >= n);
  }

let goal_permanents n : goal_predicate =
  {
    name = sprintf "permanents>=%d" n;
    check =
      (fun st -> count_player_permanents st st.Game_state.active_player >= n);
  }

type combo_target = Exclusive of int | Shared of int

(* Used only while compiling the goal. The predicate captures immutable
   indexes, so simultaneous checks share no mutable state. *)
type combo_name = {
  mutable eligible : int list;
  mutable target : combo_target;
}

type combo_matcher =
  | Copies of string list
  | Distinct_pair of string list * string list
  | Assignment of {
      by_front : (string * combo_target) list iarray;
      demand : int iarray;
      slots : int iarray iarray;
    }

let combo_front name =
  if String.contains name '/' then Card.front_face_name name else name

let combo_hash_index front ~size = String.Caseless.hash front land (size - 1)

let find_combo_target by_front name =
  let front = combo_front name in
  let rec lookup = function
    | [] -> Null
    | (key, target) :: rest ->
        if String.Caseless.equal key front then This target else lookup rest
  in
  let i = combo_hash_index front ~size:(Iarray.length by_front) in
  lookup (Iarray.get by_front i)

let compile_combo_slots slots ~n_slots =
  (* For nonblank names, Card.names_match is exactly caseless equality of
     front faces. Two distinct singletons cannot compete for a card. *)
  match slots with
  | [] -> Copies []
  | slot :: rest
    when List.for_all rest ~f:(List.equal String.Caseless.equal slot) ->
      Copies (List.map slot ~f:Card.front_face_name)
  | [ [ a ]; [ b ] ] ->
      let a = Card.front_face_name a and b = Card.front_face_name b in
      if String.Caseless.equal a b then Copies [ a ]
      else Distinct_pair ([ a ], [ b ])
  | _ ->
      (* A front qualifies at most once per slot, even with several aliases.
         Fronts with identical lists of eligible slots can pool their copies. *)
      let index = String.Caseless.Table.create ~size:n_slots () in
      let entries = ref [] in
      let intern slot name =
        let front = combo_front name in
        let entry =
          Hashtbl.find_or_add index front ~default:(fun () ->
              let entry = { eligible = []; target = Exclusive slot } in
              entries := (front, entry) :: !entries;
              entry)
        in
        (match entry.eligible with
        | i :: _ when i = slot -> ()
        | slots -> entry.eligible <- slot :: slots);
        entry
      in
      let targets =
        List.mapi slots ~f:(fun slot names -> List.map names ~f:(intern slot))
      in
      (* Freeze the case-insensitive lookup in power-of-two buckets. Traverse
         entries in reverse encounter order to give groups deterministic IDs. *)
      let size = Int.ceil_pow2 (Hashtbl.length index) in
      let table = Array.create ~len:size [] in
      let groups = Hashtbl.Poly.create ~size:n_slots () in
      List.iter !entries ~f:(fun (front, entry) ->
          (match entry.eligible with
          | [ _ ] -> ()
          | slots ->
              entry.target <-
                Hashtbl.find_or_add groups slots ~default:(fun () ->
                    Shared (Hashtbl.length groups)));
          let i = combo_hash_index front ~size in
          table.(i) <- (front, entry.target) :: table.(i));
      let by_front = Iarray.of_array table in
      let n_shared = Hashtbl.length groups in
      let demand = Array.create ~len:n_shared 0 in
      let seen = Array.create ~len:n_shared (-1) in
      let shared slot entry =
        match entry.target with
        | Exclusive _ -> None
        | Shared id when seen.(id) = slot -> None
        | Shared id ->
            seen.(id) <- slot;
            demand.(id) <- demand.(id) + 1;
            Some id
      in
      let choices =
        List.mapi targets ~f:(fun slot -> List.filter_map ~f:(shared slot))
      in
      (* Prefer a name that competes for fewer slots. Only the predicate
         uses this order. Tutors keep the original list, including aliases. *)
      let prefer_specific names =
        let compare a b = Int.compare demand.(a) demand.(b) in
        match names, List.min_elt names ~compare with
        | first :: _, Some best when first <> best ->
            Iarray.of_list (best :: List.filter names ~f:(fun id -> id <> best))
        | _ -> Iarray.of_list names
      in
      let slots = List.map choices ~f:prefer_specific |> Iarray.of_list in
      Assignment { by_front; demand = Iarray.of_array demand; slots }

let has_matching_cards hand battlefield pid ~need
    (accept : (string -> bool) @ local) =
  let local_ remaining = ref need in
  let visit (card : Card.t) =
    (* Reject blank names before splitting. A nonblank split name can
       itself have an empty front face, as in "// Back". *)
    let name = String.strip card.name in
    if not (String.is_empty name) && accept name then decr remaining;
    !remaining = 0
  in
  List.exists hand ~f:visit
  || (List.exists battlefield ~f:(fun (perm : Game_state.Permanent.t) ->
          Game_state.Player_id.equal perm.controller pid && visit perm.card))
     [@nontail]

let has_copies hand battlefield pid fronts need =
  let matches name = List.mem fronts name ~equal:String.Caseless.equal in
  let accept name =
    matches name
    || (String.contains name '/' && matches (Card.front_face_name name))
  in
  (has_matching_cards hand battlefield pid ~need accept) [@nontail]

let assign_shared_slots slots (bucket : (int -> int) @ local)
    (matched : bool array @ local) (offset : int array @ local) =
  let n_buckets = Array.length offset - 1 in
  let n_slots = Iarray.length slots in
  (* Convert counts into contiguous ranges of physical copies. The cursor
     points at the next free copy until a group fills up. After that every
     copy stays occupied, and the cursor rotates through possible owners. *)
  let local_ cursor = Array.create_local ~len:n_buckets 0 in
  for i = 0 to n_buckets - 1 do
    cursor.(i) <- offset.(i);
    offset.(i + 1) <- offset.(i + 1) + offset.(i)
  done;
  let local_ owner = Array.create_local ~len:offset.(n_buckets) (-1) in
  let local_ seen = Array.create_local ~len:n_buckets (-1) in
  (* Try a free copy first. Otherwise move one of the occupied copies'
     owners onto another card along an augmenting path. *)
  let rec assign ~stamp slot =
    let choices = Iarray.get slots slot in
    let take_free id =
      let group = bucket id in
      let i = cursor.(group) in
      if i = offset.(group + 1) || owner.(i) >= 0 then false
      else (
        cursor.(group) <- i + 1;
        owner.(i) <- slot;
        true)
    in
    let displace id =
      let group = bucket id in
      let rec replace i stop =
        if i = stop then false
        else if assign ~stamp owner.(i) then (
          (* Skip settled owners on the next search, wrapping if necessary. *)
          cursor.(group) <- i + 1;
          seen.(group) <- -1;
          owner.(i) <- slot;
          true)
        else replace (i + 1) stop
      in
      if seen.(group) = stamp then false
      else (
        seen.(group) <- stamp;
        let start = cursor.(group) in
        replace start offset.(group + 1)
        || (replace offset.(group) start) [@nontail])
    in
    Iarray.exists choices ~f:take_free
    || (Iarray.exists choices ~f:displace) [@nontail]
  in
  (* Share failed searches across each pass. A successful reassignment can
     open paths hidden by an earlier search, so retry with fresh marks
     after progress. With no progress the matching never changed and we
     exhausted every augmenting path. The decreasing count is the stamp. *)
  let rec pass remaining =
    let local_ missing = ref 0 in
    for slot = 0 to n_slots - 1 do
      if not matched.(slot) then (
        if assign ~stamp:remaining slot then matched.(slot) <- true
        else incr missing)
    done;
    !missing = 0 || (!missing < remaining && pass !missing)
  in
  (pass n_slots) [@nontail]

let combo_slots_satisfied_local hand battlefield pid ~by_front ~demand ~n_cards
    ~slots =
  let n_shared = Iarray.length demand in
  let n_slots = Iarray.length slots in
  let local_ matched = Array.create_local ~len:n_slots false in
  (* Index small goals directly. For wide goals only insert observed groups.
     At most n_cards buckets can fill, so probing always finds a match or an
     empty bucket. Unseen IDs read zero copies from those empty buckets. *)
  let size = Int.min n_shared (Int.ceil_pow2 (2 * n_cards)) in
  let sparse = size < n_shared in
  let local_ keys = Array.create_local ~len:(if sparse then size else 0) (-1) in
  let rec find id i =
    if keys.(i) = -1 || keys.(i) = id then i
    else find id ((i + 1) land (size - 1))
  in
  let bucket id =
    if sparse then find id (id land (size - 1)) else id
  in
  let local_ offset = Array.create_local ~len:(size + 1) 0 in
  (* Distinct exclusive slots and cards accepted by every slot can prove
     success during the scan. Count other shared copies for assignment. *)
  let accept name =
    match find_combo_target by_front name with
    | Null -> false
    | This (Shared id) ->
        let i = bucket id in
        if sparse then keys.(i) <- id;
        offset.(i + 1) <- offset.(i + 1) + 1;
        Iarray.get demand id = n_slots
    | This (Exclusive slot) ->
        let available = not matched.(slot) in
        matched.(slot) <- true;
        available
  in
  (* Reserve forced copies before any flexible slot can take them. *)
  let reserve slot choices =
    if matched.(slot) then true
    else
      match Iarray.length choices with
      | 0 -> false
      | 1 ->
          let id = bucket (Iarray.get choices 0) in
          offset.(id + 1) <- offset.(id + 1) - 1;
          matched.(slot) <- true;
          offset.(id + 1) >= 0
      | _ -> true
  in
  has_matching_cards hand battlefield pid ~need:n_slots accept
  || (n_shared > 0
     && Iarray.for_alli slots ~f:reserve
     && (assign_shared_slots slots bucket matched offset) [@nontail])

let format_combo_slots slots =
  List.map slots ~f:(String.concat ~sep:"|") |> String.concat ~sep:"+"

let goal_combo ?name ~(zone : [ `In_hand_or_play | `On_battlefield ])
    (slots : string list list) : goal_predicate =
  let clean_slots =
    List.map slots ~f:(fun alts ->
        List.map alts ~f:String.strip |> List.filter ~f:(Fn.non String.is_empty))
    |> List.filter ~f:(Fn.non List.is_empty)
  in
  let combo_zone = Combo_zone.of_poly zone in
  let default_name =
    let prefix =
      match combo_zone with
      | Combo_zone.In_hand_or_play -> "combo"
      | Combo_zone.On_battlefield -> "combo-in-play"
    in
    sprintf "%s:%s" prefix (format_combo_slots clean_slots)
  in
  let goal_name = Option.value name ~default:default_name in
  let n_slots = List.length clean_slots in
  let matcher = compile_combo_slots clean_slots ~n_slots in
  let check st =
    if n_slots = 0 then false
    else
      let pid = st.Game_state.active_player in
      let hand =
        match combo_zone with
        | Combo_zone.On_battlefield -> []
        | Combo_zone.In_hand_or_play -> (Game_state.player st pid).hand
      in
      let n_cards = List.length hand + count_player_permanents st pid in
      if n_cards < n_slots then false
      else
        match matcher with
        | Copies fronts -> has_copies hand st.battlefield pid fronts n_slots
        | Distinct_pair (a, b) ->
            has_copies hand st.battlefield pid a 1
            && has_copies hand st.battlefield pid b 1
        | Assignment { by_front; demand; slots } ->
            combo_slots_satisfied_local hand st.battlefield pid ~by_front
              ~demand ~n_cards ~slots
  in
  register_combo_slots ~check ~slots:clean_slots;
  { name = goal_name; check }

let parse_combo_prefix lhs_raw =
  let s = String.strip lhs_raw in
  let lower = String.lowercase s in
  if String.equal lower "combo" then Some (Ok (`In_hand_or_play, None))
  else if String.equal lower "combo-in-play" then Some (Ok (`On_battlefield, None))
  else if String.is_prefix lower ~prefix:"combo[" && String.is_suffix s ~suffix:"]"
  then
    let label = String.strip (String.slice s 6 (String.length s - 1)) in
    if String.is_empty label then
      Some (Or_error.error_s [%message "Empty combo label" (lhs_raw : string)])
    else Some (Ok (`In_hand_or_play, Some label))
  else if
    String.is_prefix lower ~prefix:"combo-in-play["
    && String.is_suffix s ~suffix:"]"
  then
    let label = String.strip (String.slice s 14 (String.length s - 1)) in
    if String.is_empty label then
      Some (Or_error.error_s [%message "Empty combo label" (lhs_raw : string)])
    else Some (Ok (`On_battlefield, Some label))
  else None

let parse_combo_slots ~spec rhs =
  let rhs = String.strip rhs in
  if String.is_empty rhs then
    Or_error.error_s
      [%message "Combo goal requires at least one card slot" (spec : string)]
  else
    String.split rhs ~on:'+'
    |> List.map ~f:(fun slot_raw ->
           let slot_s = String.strip slot_raw in
           if String.is_empty slot_s then
             Or_error.error_s [%message "Empty slot in combo goal" (spec : string)]
           else
             let alts = String.split slot_s ~on:'|' |> List.map ~f:String.strip in
             if List.exists alts ~f:String.is_empty then
               Or_error.error_s
                 [%message "Empty alternative in combo goal" (spec : string)]
             else Ok alts)
    |> Or_error.combine_errors

let parse_goal_spec spec =
  let raw = String.strip spec in
  let lower = String.lowercase raw in
  if String.equal lower "commander" || String.equal lower "commander-cast" then
    Ok goal_commander_cast
  else
    match String.lsplit2 raw ~on:':' with
    | None ->
        Or_error.error_s
          [%message
            "Unknown goal spec (supported: commander, mana:N, lands:N, hand:N, permanents:N, combo:A+B, combo-in-play:A+B)"
              (spec : string)]
    | Some (lhs_raw, rhs_raw) -> (
        let lhs = String.lowercase (String.strip lhs_raw) in
        let rhs = String.strip rhs_raw in
        match parse_combo_prefix lhs_raw with
        | Some (Error _ as err) -> err
        | Some (Ok (zone, label)) ->
            let open Or_error.Let_syntax in
            let%map slots = parse_combo_slots ~spec rhs in
            goal_combo ?name:label ~zone slots
        | None -> (
            match lhs with
            | "mana" -> (
                match Int.of_string_opt rhs with
                | Some n when n > 0 -> Ok (goal_mana_threshold n)
                | _ ->
                    Or_error.error_s
                      [%message "Invalid mana goal threshold" (spec : string)])
            | "lands" -> (
                match Int.of_string_opt rhs with
                | Some n when n > 0 -> Ok (goal_lands_threshold n)
                | _ ->
                    Or_error.error_s
                      [%message "Invalid lands goal threshold" (spec : string)])
            | "hand" -> (
                match Int.of_string_opt rhs with
                | Some n when n > 0 -> Ok (goal_hand_size n)
                | _ ->
                    Or_error.error_s
                      [%message "Invalid hand goal threshold" (spec : string)])
            | "permanents" | "board" -> (
                match Int.of_string_opt rhs with
                | Some n when n > 0 -> Ok (goal_permanents n)
                | _ ->
                    Or_error.error_s
                      [%message "Invalid permanents goal threshold" (spec : string)])
            | _ ->
                Or_error.error_s
                  [%message
                    "Unknown goal spec (supported: commander, mana:N, lands:N, hand:N, permanents:N, combo:A+B, combo-in-play:A+B)"
                      (spec : string)]))

(* === Deterministic per-game seed derivation (SplitMix64 mixing) === *)

let derive_seed base_seed game_index =
  let open Int64 in
  let x = of_int base_seed + (of_int (Int.succ game_index) * 0x9e3779b97f4a7c15L) in
  let x = (x lxor shift_right_logical x 30) * 0xbf58476d1ce4e5b9L in
  let x = (x lxor shift_right_logical x 27) * 0x94d049bb133111ebL in
  let x = x lxor shift_right_logical x 31 in
  Int.(to_int_trunc x land max_value)

(* === Single-game execution === *)

(* Immutable, mode-checked worker inputs crossing [portable] and [contended]
   across OCaml 5 domains. Unpacking [Strategy.STRATEGY]'s [@@ portable]
   functions into a record of [@@ portable] fields lets any [(module STRATEGY)]
   cross domain boundaries cleanly without breaking external callers. *)
module Worker_strategy = struct
  type t = {
    decide_mulligan :
      (mulligans_taken:int -> hand:Card.t list -> commander:Card.t -> bool)
      @@ portable;
    choose_bottom_cards :
      (count:int -> hand:Card.t list -> commander:Card.t -> int list)
      @@ portable;
    choose_land_drop : (Game_state.t -> int option) @@ portable;
    choose_cast :
      (Game_state.t ->
      available_mana:Mana.Pool.t ->
      playable_hand:(int * Card.t) list ->
      playable_command_zone:(int * Card.t) list ->
      Strategy.action)
      @@ portable;
  }

  let of_module (module S : Strategy.STRATEGY) : t =
    {
      decide_mulligan = S.decide_mulligan;
      choose_bottom_cards = S.choose_bottom_cards;
      choose_land_drop = S.choose_land_drop;
      choose_cast = S.choose_cast;
    }
end

module Worker_inputs = struct
  type t = {
    strategy : Worker_strategy.t;
    turn_limit : int;
    base_seed : int;
    starting_life : int;
    free_first_mulligan : bool;
    max_mulligans : int;
    draw_on_turn_one : bool;
    goals : goal_predicate iarray;
    priority_tutor_targets : string list list;
    deck : Deck.t;
  }
end

let make_worker_inputs
    ~strategy
    ~(config : config)
    ~priority_tutor_targets
    (deck : Deck.t) : Worker_inputs.t Modes.Portable.t =
  let ws = Worker_strategy.of_module strategy in
  {
    Modes.Portable.portable =
      {
        Worker_inputs.strategy = ws;
        turn_limit = config.turn_limit;
        base_seed = config.base_seed;
        starting_life = config.starting_life;
        free_first_mulligan = config.free_first_mulligan;
        max_mulligans = config.max_mulligans;
        draw_on_turn_one = config.draw_on_turn_one;
        goals = Iarray.of_list config.goals;
        priority_tutor_targets;
        deck;
      };
  }

let empty_snapshot : Stats.Turn_snapshot.t =
  {
    Stats.Turn_snapshot.turn = 0;
    lands = 0;
    mana_available = 0;
    mana_spent = 0;
    mana_held_interaction = 0;
    cards_in_hand = 0;
    permanents = 0;
    commander_in_play = false;
  }

let run_mulligans (ws : Worker_strategy.t) (w : Worker_inputs.t) state =
  let pid = state.Game_state.active_player in
  let rec loop st mulls =
    let st = Game_state.draw_cards st pid 7 in
    let hand = (Game_state.player st pid).hand in
    let keep =
      mulls >= w.max_mulligans
      || ws.decide_mulligan ~mulligans_taken:mulls ~hand ~commander:w.deck.commander
    in
    if keep then
      let to_bottom =
        if w.free_first_mulligan then Int.max 0 (mulls - 1) else mulls
      in
      let st =
        if to_bottom <= 0 then st
        else
          let indices =
            ws.choose_bottom_cards ~count:to_bottom ~hand ~commander:w.deck.commander
          in
          Game_state.put_hand_indices_on_bottom st pid indices
      in
      Game_state.update_player st pid ~f:(fun pl -> { pl with mulligans_taken = mulls })
    else
      let st = Game_state.return_hand_to_library_and_shuffle st pid in
      loop st (mulls + 1)
  in
  loop state 0

let playable_options state pid =
  let p = Game_state.player state pid in
  let avail = Game_state.potential_mana_pool state pid in
  let playable_hand =
    List.filter_mapi p.hand ~f:(fun i (c : Card.t) ->
        if (not (Card.is_land c)) && Mana.Pool.can_pay avail c.mana_cost then
          Some (i, c)
        else None)
  in
  let playable_cmd =
    List.filter_mapi p.command_zone ~f:(fun i c ->
        let cost = Card.effective_cost_with_tax ~commander_tax:p.commander_tax c in
        if Mana.Pool.can_pay avail cost then Some (i, c) else None)
  in
  (avail, playable_hand, playable_cmd)

let play_lands_phase (ws : Worker_strategy.t) state =
  let pid = state.Game_state.active_player in
  let rec loop st =
    if not (Game_state.can_play_land st pid) then st
    else
      match ws.choose_land_drop st with
      | None -> st
      | Some idx -> (
          match Game_state.play_land_from_hand st pid idx with
          | None -> st
          | Some next_st -> loop next_st)
  in
  loop state

let play_main_phase (ws : Worker_strategy.t) state =
  let pid = state.Game_state.active_player in
  let rec loop st steps mana_spent mana_held =
    if steps > 40 then (st, mana_spent, mana_held)
    else
      let st = play_lands_phase ws st in
      let avail, playable_hand, playable_cmd = playable_options st pid in
      if List.is_empty playable_hand && List.is_empty playable_cmd then
        (st, mana_spent, mana_held)
      else
        match
          ws.choose_cast st ~available_mana:avail ~playable_hand
            ~playable_command_zone:playable_cmd
        with
        | Strategy.Pass -> (st, mana_spent, mana_held)
        | Strategy.Hold_mana reserved ->
            (st, mana_spent, Int.max mana_held reserved)
        | Strategy.Cast (Strategy.From_hand idx) -> (
            let p = Game_state.player st pid in
            let cmc =
              match List.nth p.hand idx with
              | None -> 0
              | Some c -> c.Card.cmc
            in
            match Game_state.cast_from_hand st pid idx with
            | None -> (st, mana_spent, mana_held)
            | Some next_st ->
                loop next_st (steps + 1) (mana_spent + cmc) mana_held)
        | Strategy.Cast (Strategy.From_command_zone idx) -> (
            let p = Game_state.player st pid in
            let eff_cmc =
              match List.nth p.command_zone idx with
              | None -> 0
              | Some c ->
                  Mana.Cost.cmc
                    (Card.effective_cost_with_tax ~commander_tax:p.commander_tax c)
            in
            match Game_state.cast_from_command_zone st pid idx with
            | None -> (st, mana_spent, mana_held)
            | Some next_st ->
                loop next_st (steps + 1) (mana_spent + eff_cmc) mana_held)
  in
  let final_st, mana_spent, mana_held = loop { state with phase = Main1 } 0 0 0 in
  let p_end = Game_state.player final_st pid in
  let open_mana = Game_state.potential_mana_pool final_st pid in
  let has_payable_inter =
    List.exists p_end.hand ~f:(fun (c : Card.t) ->
        Card.is_instant_interaction c && Mana.Pool.can_pay open_mana c.mana_cost)
  in
  let held =
    if has_payable_inter then Int.max mana_held (Mana.Pool.total open_mana)
    else mana_held
  in
  (final_st, mana_spent, held)

let count_lands_and_permanents (st : Game_state.t) pid =
  let rec loop lands perms = function
    | [] -> (lands, perms)
    | (perm : Game_state.Permanent.t) :: tl ->
        if Game_state.Player_id.equal perm.controller pid then
          let lands = if Card.is_land perm.card then lands + 1 else lands in
          loop lands (perms + 1) tl
        else loop lands perms tl
  in
  loop 0 0 st.battlefield

let run_single_game_worker (w : Worker_inputs.t) ~seed : Stats.Game_record.t =
  let ws = w.strategy in
  let st =
    Game_state.init_solitaire ~seed ~starting_life:w.starting_life
      ~priority_tutor_targets:w.priority_tutor_targets w.deck
    |> run_mulligans ws w
  in
  let pid = st.active_player in
  let p0 = Game_state.player st pid in
  let mulligans_taken = p0.mulligans_taken in
  let opening_hand_size = List.length p0.hand in
  let kept_opening_seven = mulligans_taken = 0 in
  let kept_at_seven_cards = opening_hand_size = 7 in
  let n_goals = Iarray.length w.goals in
  let local_ goal_first_turns = Array.create_local ~len:n_goals 0 in
  let snapshots = Array.create ~len:w.turn_limit empty_snapshot in
  let local_ commander_cast_turn = ref 0 in
  let local_ st_ref = ref st in
  for turn_idx = 0 to w.turn_limit - 1 do
    let turn = turn_idx + 1 in
    let st = Game_state.start_turn !st_ref in
    let st =
      if turn > 1 || w.draw_on_turn_one then
        Game_state.draw_one { st with phase = Draw } pid
      else st
    in
    let st, mana_spent, mana_held = play_main_phase ws st in
    let p = Game_state.player st pid in
    if !commander_cast_turn = 0 && p.commander_casts > 0 then
      commander_cast_turn := turn;
    for gi = 0 to n_goals - 1 do
      if goal_first_turns.(gi) = 0 && (Iarray.get w.goals gi).check st then
        goal_first_turns.(gi) <- turn
    done;
    let mana_available = Game_state.total_mana_capacity st pid in
    let lands, permanents = count_lands_and_permanents st pid in
    let commander_in_play = Game_state.commander_on_battlefield st pid in
    let st = Game_state.cleanup_step st in
    let cards_in_hand = List.length (Game_state.player st pid).hand in
    snapshots.(turn_idx) <-
      {
        Stats.Turn_snapshot.turn;
        lands;
        mana_available;
        mana_spent;
        mana_held_interaction = mana_held;
        cards_in_hand;
        permanents;
        commander_in_play;
      };
    st_ref := st
  done;
  let rec build_goals gi acc =
    if gi < 0 then acc
    else
      let g = Iarray.get w.goals gi in
      let t = goal_first_turns.(gi) in
      let reached = if t = 0 then None else Some t in
      build_goals (gi - 1) ((g.name, reached) :: acc)
  in
  let goals_reached = (build_goals (n_goals - 1) []) [@nontail] in
  let commander_cast_turn =
    if !commander_cast_turn = 0 then None else Some !commander_cast_turn
  in
  {
    Stats.Game_record.seed;
    mulligans_taken;
    opening_hand_size;
    kept_opening_seven;
    kept_at_seven_cards;
    commander_cast_turn;
    turns = snapshots;
    goals_reached;
  }

let run_single_game (module S : Strategy.STRATEGY) config (deck : Deck.t) ~seed :
    Stats.Game_record.t =
  let priority_tutor_targets = priority_tutor_targets_of_goals config.goals in
  let { Modes.Portable.portable = w } =
    make_worker_inputs ~strategy:(module S) ~config ~priority_tutor_targets deck
  in
  run_single_game_worker w ~seed

(* === Batch Monte Carlo runner (OxCaml mode-checked Domain parallelism) === *)

let run_chunk (w : Worker_inputs.t) ~start_idx ~end_idx :
    Stats.Game_record.t array =
  Array.init (end_idx - start_idx) ~f:(fun offset ->
      let i = start_idx + offset in
      let seed = derive_seed w.base_seed i in
      run_single_game_worker w ~seed)

let run_games ~strategy:(module S : Strategy.STRATEGY) ~config (deck : Deck.t) :
    Stats.Game_record.t array =
  let n = Int.max 0 config.num_games in
  if n = 0 then [||]
  else
    let priority_tutor_targets = priority_tutor_targets_of_goals config.goals in
    let ({ Modes.Portable.portable = w } as portable_w) =
      make_worker_inputs ~strategy:(module S) ~config ~priority_tutor_targets deck
    in
    let max_d = Int.max 1 (Stdlib.Domain.recommended_domain_count ()) in
    let num_domains = Int.max 1 (Int.min (Int.min config.domains max_d) n) in
    if num_domains = 1 then run_chunk w ~start_idx:0 ~end_idx:n
    else
      let chunk_size = (n + num_domains - 1) / num_domains in
      let spawn_worker d =
        let start_idx = d * chunk_size in
        let end_idx = Int.min n (start_idx + chunk_size) in
        if start_idx >= end_idx then None
        else
          let worker : (unit -> Stats.Game_record.t array) @ portable once =
           fun () ->
            let { Modes.Portable.portable = w_d } = portable_w in
            run_chunk w_d ~start_idx ~end_idx
          in
          (* [Stdlib.Domain.Safe.spawn] statically mode-checks [worker] as
             [@ portable once], removing the [unsafe_multidomain] alert and
             proving at compile time that no unsynchronized mutable state
             (such as [combo_registry]) escapes across domains.
             Only [do_not_spawn_domains] is suppressed because Jane Street's
             [Multicore] runtime is not installed in this opam switch. *)
          Some
            ((Stdlib.Domain.Safe.spawn [@alert "-do_not_spawn_domains"]) worker)
      in
      let handles =
        List.init (num_domains - 1) ~f:(fun idx -> spawn_worker (idx + 1))
        |> List.filter_opt
      in
      let first_end = Int.min n chunk_size in
      let first_chunk = run_chunk w ~start_idx:0 ~end_idx:first_end in
      let rest_chunks = List.map handles ~f:Stdlib.Domain.join in
      Array.concat (first_chunk :: rest_chunks)

let simulate ~strategy:(module S : Strategy.STRATEGY) ?(config = default_config)
    (deck : Deck.t) : Stats.Simulation_summary.t =
  let records = run_games ~strategy:(module S) ~config deck in
  let goal_names = List.map config.goals ~f:(fun g -> g.name) in
  Stats.summarize ~deck_name:deck.name ~commander_name:deck.commander.name
    ~strategy_name:S.name ~turn_limit:config.turn_limit
    ~base_seed:config.base_seed ~goal_names records

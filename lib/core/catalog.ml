open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

module Tutor_target = struct
  type t =
    | Any
    | Land
    | Creature
    | Artifact
    | Instant_or_sorcery
    | Mana_rock
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]
end

module Interaction_kind = struct
  type t =
    | Counterspell
    | Removal
    | Board_wipe
    | Protection
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]
end

module Ability = struct
  type t =
    | Mana_producer of
        { produces : Mana.Production.t
        ; amount : int
        }
    | Ramp of
        { lands_fetched : int
        ; tapped : bool
        ; basic_only : bool
        ; to_hand : int
        }
    | Card_draw of int
    | Tutor of
        { target : Tutor_target.t
        ; to_hand : bool
        }
    | Interaction of Interaction_kind.t
    | Extra_land_drop of int
    | Landfall_draw of int
    | Enters_tapped
    | Haste
    | Enters_tapped_after of int
    | Enters_tapped_unless_reveal of string list
    | Return_land_on_entry
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Role = struct
  type t =
    | Land
    | Mana_producer
    | Ramp
    | Card_draw
    | Tutor
    | Counterspell
    | Removal
    | Board_wipe
    | Protection
    | Threat
    | Utility
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  let to_string = function
    | Land -> "Land"
    | Mana_producer -> "Mana_producer"
    | Ramp -> "Ramp"
    | Card_draw -> "Card_draw"
    | Tutor -> "Tutor"
    | Counterspell -> "Counterspell"
    | Removal -> "Removal"
    | Board_wipe -> "Board_wipe"
    | Protection -> "Protection"
    | Threat -> "Threat"
    | Utility -> "Utility"
  ;;
end

module Entry = struct
  type t =
    { name : string
    ; mana_cost : Mana.Cost.t
    ; cmc : int
    ; supertypes : Card_metadata.Supertype.t list
    ; card_types : Card_metadata.Card_type.t list
    ; subtypes : string list
    ; abilities : Ability.t list
    ; power : int option
    ; toughness : int option
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let make
        ~name
        ?(mana_cost = Mana.Cost.zero)
        ?(supertypes = [])
        ~card_types
        ?(subtypes = [])
        ?(abilities = [])
        ?power
        ?toughness
        ()
    =
    { name
    ; mana_cost
    ; cmc = Mana.Cost.cmc mana_cost
    ; supertypes
    ; card_types
    ; subtypes
    ; abilities
    ; power
    ; toughness
    }
  ;;

  let of_metadata ?(abilities = []) (meta : Card_metadata.t) : t =
    { name = meta.name
    ; mana_cost = meta.mana_cost
    ; cmc = meta.cmc
    ; supertypes = meta.supertypes
    ; card_types = meta.card_types
    ; subtypes = meta.subtypes
    ; abilities
    ; power = meta.power
    ; toughness = meta.toughness
    }
  ;;

  let front_face_name_portable name =
    let s = String.strip name in
    match String.substr_index s ~pattern:"//" with
    | None -> s
    | Some idx -> String.strip (String.prefix s idx)
  ;;

  let names_match_portable a b =
    let a = String.strip a in
    let b = String.strip b in
    if String.is_empty a || String.is_empty b
    then false
    else
      String.Caseless.equal a b
      || String.Caseless.equal
           (front_face_name_portable a)
           (front_face_name_portable b)
  ;;

  let name_matches ~target t = names_match_portable target t.name

  let rec has_card_type (target : Card_metadata.Card_type.t) (xs : Card_metadata.Card_type.t list) =
    match xs with
    | [] -> false
    | ct :: tl ->
      (match ct, target with
       | Land, Land
       | Creature, Creature
       | Artifact, Artifact
       | Enchantment, Enchantment
       | Instant, Instant
       | Sorcery, Sorcery
       | Planeswalker, Planeswalker
       | Battle, Battle
       | Kindred, Kindred -> true
       | _ -> has_card_type target tl)
  ;;

  let rec has_supertype (target : Card_metadata.Supertype.t) (xs : Card_metadata.Supertype.t list) =
    match xs with
    | [] -> false
    | st :: tl ->
      (match st, target with
       | Basic, Basic
       | Legendary, Legendary
       | Snow, Snow
       | World, World
       | Ongoing, Ongoing -> true
       | _ -> has_supertype target tl)
  ;;

  let is_land t = has_card_type Card_metadata.Card_type.Land t.card_types

  let is_basic_land t =
    is_land t && has_supertype Card_metadata.Supertype.Basic t.supertypes
  ;;

  let is_legendary t = has_supertype Card_metadata.Supertype.Legendary t.supertypes
  let is_creature t = has_card_type Card_metadata.Card_type.Creature t.card_types
  let is_artifact t = has_card_type Card_metadata.Card_type.Artifact t.card_types
  let is_enchantment t = has_card_type Card_metadata.Card_type.Enchantment t.card_types
  let is_instant t = has_card_type Card_metadata.Card_type.Instant t.card_types
  let is_sorcery t = has_card_type Card_metadata.Card_type.Sorcery t.card_types

  let is_permanent t =
    let rec loop = function
      | [] -> false
      | (Card_metadata.Card_type.Land
        | Creature
        | Artifact
        | Enchantment
        | Planeswalker
        | Battle)
        :: _ -> true
      | (Instant | Sorcery | Kindred) :: tl -> loop tl
    in
    loop t.card_types
  ;;

  let enters_tapped t =
    let rec loop = function
      | [] -> false
      | Ability.Enters_tapped :: _ -> true
      | _ :: tl -> loop tl
    in
    loop t.abilities
  ;;

  let has_haste t =
    let rec loop = function
      | [] -> false
      | Ability.Haste :: _ -> true
      | _ :: tl -> loop tl
    in
    loop t.abilities
  ;;

  let mana_productions t =
    List.filter_map t.abilities ~f:(function
      | Ability.Mana_producer { produces; amount } -> Some (produces, amount)
      | _ -> None)
  ;;

  let is_mana_producer t =
    let rec loop = function
      | [] -> false
      | Ability.Mana_producer _ :: _ -> true
      | _ :: tl -> loop tl
    in
    loop t.abilities
  ;;

  let max_mana_produced t =
    let rec loop acc = function
      | [] -> acc
      | Ability.Mana_producer { amount; _ } :: tl -> loop (acc + amount) tl
      | _ :: tl -> loop acc tl
    in
    loop 0 t.abilities
  ;;

  let is_mana_rock t = is_artifact t && (not (is_land t)) && is_mana_producer t
  let is_mana_dork t = is_creature t && (not (is_land t)) && is_mana_producer t

  let is_ramp t =
    (not (is_land t))
    && (is_mana_producer t
        || List.exists t.abilities ~f:(function
          | Ability.Ramp _ | Ability.Extra_land_drop _ -> true
          | _ -> false))
  ;;

  let is_card_draw t =
    List.exists t.abilities ~f:(function
      | Ability.Card_draw n when n > 0 -> true
      | Ability.Landfall_draw n when n > 0 -> true
      | _ -> false)
  ;;

  let is_tutor t =
    List.exists t.abilities ~f:(function
      | Ability.Tutor _ -> true
      | _ -> false)
  ;;

  let is_interaction t =
    List.exists t.abilities ~f:(function
      | Ability.Interaction _ -> true
      | _ -> false)
  ;;

  let is_instant_interaction t = is_instant t && is_interaction t

  let extra_land_drops t =
    let rec loop acc = function
      | [] -> acc
      | Ability.Extra_land_drop n :: tl -> loop (acc + n) tl
      | _ :: tl -> loop acc tl
    in
    loop 0 t.abilities
  ;;

  let landfall_draws t =
    let rec loop acc = function
      | [] -> acc
      | Ability.Landfall_draw n :: tl -> loop (acc + n) tl
      | _ :: tl -> loop acc tl
    in
    loop 0 t.abilities
  ;;

  let colors t = Mana.Cost.colors t.mana_cost

  let color_identity t =
    let set = List.fold (colors t) ~init:Color.Set.empty ~f:Set.add in
    let set =
      List.fold (mana_productions t) ~init:set ~f:(fun acc (prod, _) ->
        match prod with
        | Mana.Production.Fixed col -> Set.add acc col
        | Mana.Production.Choice cols -> List.fold cols ~init:acc ~f:Set.add
        | Mana.Production.Colorless | Mana.Production.Any_color -> acc)
    in
    List.filter Color.all ~f:(Set.mem set)
  ;;

  let to_metadata ?color_identity:ci_opt ?(oracle_text = "") ?(keywords = []) t =
    let ci =
      match ci_opt with
      | Some ci -> ci
      | None -> Color_identity.of_list (color_identity t)
    in
    let kws =
      if has_haste t
         && not (List.mem keywords Card_metadata.Keyword.Haste ~equal:Card_metadata.Keyword.equal)
      then Card_metadata.Keyword.Haste :: keywords
      else keywords
    in
    Card_metadata.make
      ~name:t.name
      ~mana_cost:t.mana_cost
      ~cmc:t.cmc
      ~color_identity:ci
      ~supertypes:t.supertypes
      ~card_types:t.card_types
      ~subtypes:t.subtypes
      ?power:t.power
      ?toughness:t.toughness
      ~keywords:kws
      ~oracle_text
      ()
  ;;

  let effective_cost_with_tax ~commander_tax t =
    Mana.Cost.add_generic t.mana_cost (2 * commander_tax)
  ;;

  let to_string t =
    let types =
      List.map t.card_types ~f:Card_metadata.Card_type.to_string |> String.concat ~sep:" "
    in
    let subtypes =
      match t.subtypes with
      | [] -> ""
      | xs -> " - " ^ String.concat xs ~sep:" "
    in
    if is_land t
    then sprintf "%s (%s%s)" t.name types subtypes
    else
      sprintf
        "%s %s (%s%s, CMC %d)"
        t.name
        (Mana.Cost.to_string t.mana_cost)
        types
        subtypes
        t.cmc
  ;;
end

module Traits = struct
  type t =
    { is_land : bool
    ; is_basic_land : bool
    ; is_mana_producer : bool
    ; mana_productions : (Mana.Production.t * int) list
    ; max_mana_produced : int
    ; is_mana_rock : bool
    ; is_mana_dork : bool
    ; is_ramp : bool
    ; ramp_lands_fetched : int
    ; is_card_draw : bool
    ; draw_amount : int
    ; is_tutor : bool
    ; tutor_targets : Tutor_target.t list
    ; is_interaction : bool
    ; interaction_kinds : Interaction_kind.t list
    ; is_instant_interaction : bool
    ; extra_land_drops : int
    ; landfall_draws : int
    ; enters_tapped : bool
    ; has_haste : bool
    ; roles : Role.t list
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  let of_entry (e : Entry.t) : t =
    let is_land = Entry.is_land e in
    let is_basic_land = Entry.is_basic_land e in
    let mana_productions = Entry.mana_productions e in
    let is_mana_producer = not (List.is_empty mana_productions) in
    let max_mana_produced = Entry.max_mana_produced e in
    let is_mana_rock = Entry.is_mana_rock e in
    let is_mana_dork = Entry.is_mana_dork e in
    let is_ramp = Entry.is_ramp e in
    let ramp_lands_fetched =
      List.sum (module Int) e.abilities ~f:(function
        | Ability.Ramp { lands_fetched; _ } -> lands_fetched
        | _ -> 0)
    in
    let draw_amount =
      List.sum (module Int) e.abilities ~f:(function
        | Ability.Card_draw n | Ability.Landfall_draw n -> Int.max 0 n
        | _ -> 0)
    in
    let is_card_draw = draw_amount > 0 in
    let tutor_targets =
      List.filter_map e.abilities ~f:(function
        | Ability.Tutor { target; _ } -> Some target
        | _ -> None)
      |> List.dedup_and_sort ~compare:Tutor_target.compare
    in
    let is_tutor = not (List.is_empty tutor_targets) in
    let interaction_kinds =
      List.filter_map e.abilities ~f:(function
        | Ability.Interaction k -> Some k
        | _ -> None)
      |> List.dedup_and_sort ~compare:Interaction_kind.compare
    in
    let is_interaction = not (List.is_empty interaction_kinds) in
    let is_instant_interaction = Entry.is_instant e && is_interaction in
    let extra_land_drops = Entry.extra_land_drops e in
    let landfall_draws = Entry.landfall_draws e in
    let enters_tapped = Entry.enters_tapped e in
    let has_haste = Entry.has_haste e in
    let roles =
      let q = Queue.create () in
      if is_land then Queue.enqueue q Role.Land;
      if is_mana_producer then Queue.enqueue q Role.Mana_producer;
      if is_ramp then Queue.enqueue q Role.Ramp;
      if is_card_draw then Queue.enqueue q Role.Card_draw;
      if is_tutor then Queue.enqueue q Role.Tutor;
      List.iter interaction_kinds ~f:(function
        | Counterspell -> Queue.enqueue q Role.Counterspell
        | Removal -> Queue.enqueue q Role.Removal
        | Board_wipe -> Queue.enqueue q Role.Board_wipe
        | Protection -> Queue.enqueue q Role.Protection);
      if Queue.is_empty q
      then
        if Entry.is_creature e || Entry.is_permanent e
        then Queue.enqueue q Role.Threat
        else Queue.enqueue q Role.Utility;
      Queue.to_list q |> List.dedup_and_sort ~compare:Role.compare
    in
    { is_land
    ; is_basic_land
    ; is_mana_producer
    ; mana_productions
    ; max_mana_produced
    ; is_mana_rock
    ; is_mana_dork
    ; is_ramp
    ; ramp_lands_fetched
    ; is_card_draw
    ; draw_amount
    ; is_tutor
    ; tutor_targets
    ; is_interaction
    ; interaction_kinds
    ; is_instant_interaction
    ; extra_land_drops
    ; landfall_draws
    ; enters_tapped
    ; has_haste
    ; roles
    }
  ;;
end

let infer_abilities_from_metadata (meta : Card_metadata.t) : Ability.t list =
  let front =
    Option.value_map (Card_metadata.front_face meta) ~default:meta.oracle_text ~f:(fun f ->
      f.oracle_text)
    |> String.lowercase
  in
  let low = if Card_metadata.is_mdfc meta then front else String.lowercase meta.oracle_text in
  let has sub = String.is_substring low ~substring:sub in
  let abilities = Queue.create () in
  if
    List.mem meta.keywords Card_metadata.Keyword.Haste ~equal:Card_metadata.Keyword.equal
    && (List.is_empty meta.faces
        || List.exists (String.split_on_chars front ~on:[ ','; '\n' ]) ~f:(fun part ->
          String.is_prefix (String.strip part) ~prefix:"haste"))
  then Queue.enqueue abilities Ability.Haste;
  let production_from_identity () =
    match Color_identity.to_list meta.color_identity with
    | [] -> Mana.Production.Colorless
    | [ c ] -> Mana.Production.Fixed c
    | cs -> Mana.Production.Choice cs
  in
  if Card_metadata.is_land meta
  then (
    let prod =
      if has "any color" || has "color identity" || (has "search your library" && has "land")
      then Mana.Production.Any_color
      else production_from_identity ()
    in
    let amount = if has "{c}{c}" || has "two mana" then 2 else 1 in
    Queue.enqueue abilities (Ability.Mana_producer { produces = prod; amount });
    (* Match compile_catalog's opening-board estimate for conditional lands. *)
    let entry substring = String.is_substring front ~substring in
    if
      (entry "enters tapped" || entry "enters the battlefield tapped")
      && not (entry "unless you control two or fewer other lands")
      && not (entry "unless it's your first, second, or third turn")
      && not (entry "unless you have two or more opponents")
      && not (entry "you may pay 2 life. if you don't,")
    then Queue.enqueue abilities Ability.Enters_tapped)
  else (
    (* Nonland mana producers (rocks / dorks / rituals) *)
    if
      (Card_metadata.is_artifact meta || Card_metadata.is_creature meta)
      && (has "{t}: add" || has "add one mana")
    then (
      let prod =
        if has "any color" || has "color identity"
        then Mana.Production.Any_color
        else production_from_identity ()
      in
      let amount = if has "{c}{c}" || has "two mana" then 2 else 1 in
      Queue.enqueue abilities (Ability.Mana_producer { produces = prod; amount }));
    (* Land ramp *)
    if has "search your library" && has "land" && has "onto the battlefield"
    then (
      let basic_only = has "basic land" in
      let tapped = has "tapped" in
      let lands_fetched = if has "two" then 2 else 1 in
      let to_hand = if has "into your hand" then 1 else 0 in
      Queue.enqueue
        abilities
        (Ability.Ramp { lands_fetched; tapped; basic_only; to_hand }))
    else if has "search your library" && has "into your hand"
    then Queue.enqueue abilities (Ability.Tutor { target = Any; to_hand = true });
    (* Card draw *)
    if has "draw three" || has "draw 3"
    then Queue.enqueue abilities (Ability.Card_draw 3)
    else if has "draw two" || has "draw 2"
    then Queue.enqueue abilities (Ability.Card_draw 2)
    else if has "draw a card"
    then Queue.enqueue abilities (Ability.Card_draw 1);
    (* Interaction *)
    if has "counter target"
    then Queue.enqueue abilities (Ability.Interaction Counterspell)
    else if
      has "destroy all creatures"
      || has "exile all"
      || has "all creatures get -"
      || has "return each nonland permanent"
    then Queue.enqueue abilities (Ability.Interaction Board_wipe)
    else if
      has "destroy target" || has "exile target" || has "return target nonland"
    then Queue.enqueue abilities (Ability.Interaction Removal);
    if has "gain hexproof" || has "gain indestructible" || has "protection from"
    then Queue.enqueue abilities (Ability.Interaction Protection));
  Queue.to_list abilities |> List.dedup_and_sort ~compare:Ability.compare
;;

type t =
  { by_exact : Entry.t String.Caseless.Table.t
  ; by_front : Entry.t String.Caseless.Table.t
  }

let empty () =
  { by_exact = String.Caseless.Table.create ~size:256 ()
  ; by_front = String.Caseless.Table.create ~size:256 ()
  }
;;

let add t (entry : Entry.t) =
  let entry =
    if List.is_empty entry.subtypes
    then entry
    else { entry with subtypes = Card_metadata.Type_line.normalize_subtypes entry.subtypes }
  in
  let exact = String.strip entry.name in
  Hashtbl.set t.by_exact ~key:exact ~data:entry;
  if String.contains exact '/'
  then (
    let front = Card_metadata.front_face_name exact in
    if not (String.equal front exact) then Hashtbl.set t.by_front ~key:front ~data:entry)
;;

let of_entries entries =
  let size = Int.max 64 (List.length entries) in
  let t =
    { by_exact = String.Caseless.Table.create ~size ()
    ; by_front = String.Caseless.Table.create ~size:(Int.min size 256) ()
    }
  in
  List.iter entries ~f:(add t);
  t
;;

let copy t =
  { by_exact = Hashtbl.copy t.by_exact; by_front = Hashtbl.copy t.by_front }
;;

let merge ~base ~overlay =
  let merged = copy base in
  Hashtbl.data overlay.by_exact
  |> List.sort ~compare:(fun a b -> String.Caseless.compare a.Entry.name b.Entry.name)
  |> List.iter ~f:(add merged);
  merged
;;

let size t = Hashtbl.length t.by_exact

let find t name =
  let key = String.strip name in
  match Hashtbl.find t.by_exact key with
  | Some _ as hit -> hit
  | None ->
    let front = Card_metadata.front_face_name key in
    (match Hashtbl.find t.by_exact front with
     | Some _ as hit -> hit
     | None -> Hashtbl.find t.by_front front)
;;

let mem t name = Option.is_some (find t name)

let all_entries t =
  Hashtbl.data t.by_exact
  |> List.sort ~compare:(fun a b -> String.Caseless.compare a.Entry.name b.Entry.name)
;;

let load_sexp_file ?base path =
  Or_error.try_with (fun () ->
    let tbl =
      match base with
      | Some b -> copy b
      | None ->
        { by_exact = String.Caseless.Table.create ~size:16384 ()
        ; by_front = String.Caseless.Table.create ~size:512 ()
        }
    in
    let conv_failed = ref false in
    (try
       let parse ic =
         let state =
           Parsexp.Eager.State.create ~no_sexp_is_error:false (fun _state sexp ->
             let entry =
               try Entry.t_of_sexp sexp with
               | exn ->
                 conv_failed := true;
                 raise exn
             in
             add tbl entry)
         in
         let buf = Bytes.create 65536 in
         let rec loop stack =
           let n = In_channel.input ic ~buf ~pos:0 ~len:(Bytes.length buf) in
           if n = 0
           then Parsexp.Eager.feed_eoi state stack
           else loop (Parsexp.Eager.feed_subbytes state buf ~pos:0 ~len:n stack)
         in
         loop Parsexp.Eager.Stack.empty
       in
       In_channel.with_file path ~f:(fun ic ->
         match Shipped_catalog.find ic with
         | None -> parse ic
         | Some data ->
           let reader = Array.bin_reader_t Entry.bin_reader_t in
           Array.iter (Bin_prot.Reader.of_string reader data) ~f:(add tbl))
     with
     | exn when !conv_failed ->
       ignore (Sexp.load_sexps_conv_exn path Entry.t_of_sexp : Entry.t list);
       raise exn);
    tbl)
  |> Or_error.tag_s ~tag:[%message "loading sexp catalog" (path : string)]
;;

let resolve_metadata t (meta : Card_metadata.t) : Entry.t =
  match find t meta.name with
  | Some entry -> entry
  | None ->
    let abilities = infer_abilities_from_metadata meta in
    Entry.of_metadata ~abilities meta
;;

module Audit_report = struct
  type t =
    { deck_name : string
    ; total_cards : int
    ; unique_cards : int
    ; catalog_hits : int
    ; unique_hits : int
    ; coverage_rate : float
    ; classified_cards : int
    ; missing_cards : string list
    ; unclassified_cards : string list
    ; lands_without_mana : string list
    ; role_counts : (Role.t * int) list
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  let to_string t =
    let buf = Buffer.create 512 in
    let p fmt = bprintf buf fmt in
    p "Deck: %s\n" t.deck_name;
    p
      "  Coverage:       %d/%d cards (%.1f%%) | %d/%d unique\n"
      t.catalog_hits
      t.total_cards
      (t.coverage_rate *. 100.0)
      t.unique_hits
      t.unique_cards;
    p
      "  Classified:     %d/%d catalog hits have >=1 structured ability\n"
      t.classified_cards
      t.catalog_hits;
    if not (List.is_empty t.role_counts)
    then (
      let roles_s =
        List.map t.role_counts ~f:(fun (r, n) -> sprintf "%s=%d" (Role.to_string r) n)
        |> String.concat ~sep:", "
      in
      p "  Role breakdown: %s\n" roles_s);
    if List.is_empty t.missing_cards
    then p "  Missing:        0\n"
    else (
      p "  Missing (%d):\n" (List.length t.missing_cards);
      List.iter t.missing_cards ~f:(fun name -> p "    - %s\n" name));
    if not (List.is_empty t.lands_without_mana)
    then (
      p "  Lands w/o mana (%d):\n" (List.length t.lands_without_mana);
      List.iter t.lands_without_mana ~f:(fun name -> p "    - %s\n" name));
    if not (List.is_empty t.unclassified_cards)
    then (
      p "  Unclassified (%d):\n" (List.length t.unclassified_cards);
      List.iter t.unclassified_cards ~f:(fun name -> p "    - %s\n" name));
    Buffer.contents buf
  ;;
end

module Pod_audit_report = struct
  type t =
    { catalog_size : int
    ; total_cards : int
    ; total_hits : int
    ; overall_coverage_rate : float
    ; seats : (string * Audit_report.t) list
    ; all_missing_cards : string list
    ; all_unclassified_cards : string list
    ; all_lands_without_mana : string list
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  let to_string t =
    let buf = Buffer.create 2048 in
    let p fmt = bprintf buf fmt in
    p "==============================================================================\n";
    p " POD CATALOG COVERAGE AUDIT (%d cards indexed)\n" t.catalog_size;
    p
      " Overall: %d/%d cards covered (%.1f%%) | missing=%d | unclassified=%d | land_flags=%d\n"
      t.total_hits
      t.total_cards
      (t.overall_coverage_rate *. 100.0)
      (List.length t.all_missing_cards)
      (List.length t.all_unclassified_cards)
      (List.length t.all_lands_without_mana);
    p "==============================================================================\n\n";
    List.iter t.seats ~f:(fun (seat_name, report) ->
      p "[%s] %s\n" seat_name (Audit_report.to_string report));
    Buffer.contents buf
  ;;
end

let audit_names ?(deck_name = "Deck") catalog names : Audit_report.t =
  let total_cards = List.length names in
  let unique_seen = String.Caseless.Hash_set.create () in
  let missing_set = String.Caseless.Hash_set.create () in
  let unclass_set = String.Caseless.Hash_set.create () in
  let land_flag_set = String.Caseless.Hash_set.create () in
  let missing = Queue.create () in
  let unclassified = Queue.create () in
  let lands_without_mana = Queue.create () in
  let role_counts_tbl = Hashtbl.create (module Role) in
  let catalog_hits = ref 0 in
  let unique_hits = ref 0 in
  let classified_cards = ref 0 in
  List.iter names ~f:(fun raw_name ->
    let name = String.strip raw_name in
    let is_new_unique = not (Hash_set.mem unique_seen name) in
    if is_new_unique then Hash_set.add unique_seen name;
    match find catalog name with
    | None ->
      if not (Hash_set.mem missing_set name)
      then (
        Hash_set.add missing_set name;
        Queue.enqueue missing name)
    | Some entry ->
      Int.incr catalog_hits;
      if is_new_unique then Int.incr unique_hits;
      if not (List.is_empty entry.abilities)
      then Int.incr classified_cards
      else if not (Hash_set.mem unclass_set entry.name)
      then (
        Hash_set.add unclass_set entry.name;
        Queue.enqueue unclassified entry.name);
      if Entry.is_land entry && not (Entry.is_mana_producer entry)
      then
        if not (Hash_set.mem land_flag_set entry.name)
        then (
          Hash_set.add land_flag_set entry.name;
          Queue.enqueue lands_without_mana entry.name);
      let traits = Traits.of_entry entry in
      List.iter traits.roles ~f:(fun role ->
        Hashtbl.update role_counts_tbl role ~f:(function
          | None -> 1
          | Some n -> n + 1)));
  let unique_cards = Hash_set.length unique_seen in
  let coverage_rate =
    if total_cards = 0
    then 1.0
    else Float.of_int !catalog_hits /. Float.of_int total_cards
  in
  let role_counts =
    Role.all
    |> List.filter_map ~f:(fun r ->
      Hashtbl.find role_counts_tbl r |> Option.map ~f:(fun n -> r, n))
  in
  { Audit_report.deck_name
  ; total_cards
  ; unique_cards
  ; catalog_hits = !catalog_hits
  ; unique_hits = !unique_hits
  ; coverage_rate
  ; classified_cards = !classified_cards
  ; missing_cards = Queue.to_list missing |> List.sort ~compare:String.Caseless.compare
  ; unclassified_cards =
      Queue.to_list unclassified |> List.sort ~compare:String.Caseless.compare
  ; lands_without_mana =
      Queue.to_list lands_without_mana |> List.sort ~compare:String.Caseless.compare
  ; role_counts
  }
;;

let audit_decklist catalog (deck : Decklist.t) : Audit_report.t =
  audit_names ~deck_name:deck.name catalog (Decklist.expanded_names deck)
;;

let audit_pod catalog (pod : Decklist.Pod.t) : Pod_audit_report.t =
  let seats =
    List.map pod ~f:(fun (s : Decklist.Pod_seat.t) ->
      s.seat_name, audit_decklist catalog s.deck)
  in
  let total_cards =
    List.sum (module Int) seats ~f:(fun (_, r) -> r.Audit_report.total_cards)
  in
  let total_hits =
    List.sum (module Int) seats ~f:(fun (_, r) -> r.Audit_report.catalog_hits)
  in
  let overall_coverage_rate =
    if total_cards = 0
    then 1.0
    else Float.of_int total_hits /. Float.of_int total_cards
  in
  let dedup lists =
    List.concat lists |> List.dedup_and_sort ~compare:String.Caseless.compare
  in
  { Pod_audit_report.catalog_size = size catalog
  ; total_cards
  ; total_hits
  ; overall_coverage_rate
  ; seats
  ; all_missing_cards = dedup (List.map seats ~f:(fun (_, r) -> r.missing_cards))
  ; all_unclassified_cards =
      dedup (List.map seats ~f:(fun (_, r) -> r.unclassified_cards))
  ; all_lands_without_mana =
      dedup (List.map seats ~f:(fun (_, r) -> r.lands_without_mana))
  }
;;

module Snapshot = struct
  type catalog = t

  type t =
    { by_exact : (string * Entry.t) iarray
    ; by_front : (string * Entry.t) iarray
    }

  let build_sorted_iarray (tbl : Entry.t String.Caseless.Table.t) =
    Hashtbl.to_alist tbl
    |> List.map ~f:(fun (k, v) -> String.lowercase k, v)
    |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    |> Iarray.of_list
  ;;

  let of_catalog (cat : catalog) : t =
    { by_exact = build_sorted_iarray cat.by_exact
    ; by_front = build_sorted_iarray cat.by_front
    }
  ;;

  let size t = Iarray.length t.by_exact

  let bsearch_entry (arr : (string * Entry.t) iarray) (needle : string) : Entry.t option =
    let rec go lo hi =
      if lo > hi
      then None
      else (
        let mid = lo + ((hi - lo) / 2) in
        let k, v = Iarray.get arr mid in
        let c = String.compare needle k in
        if c = 0 then Some v else if c < 0 then go lo (mid - 1) else go (mid + 1) hi)
    in
    go 0 (Iarray.length arr - 1)
  ;;

  let front_face_lower s =
    match String.substr_index s ~pattern:"//" with
    | None -> s
    | Some idx -> String.strip (String.prefix s idx)
  ;;

  let find t name =
    let key = String.lowercase (String.strip name) in
    match bsearch_entry t.by_exact key with
    | Some _ as hit -> hit
    | None ->
      let front = front_face_lower key in
      (match bsearch_entry t.by_exact front with
       | Some _ as hit -> hit
       | None -> bsearch_entry t.by_front front)
  ;;

  let mem t name = Option.is_some (find t name)

  let all_entries t =
    Iarray.to_list t.by_exact
    |> List.map ~f:snd
    |> List.sort ~compare:(fun a b -> String.Caseless.compare a.Entry.name b.Entry.name)
  ;;
end

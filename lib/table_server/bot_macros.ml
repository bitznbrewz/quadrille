open! Core
open Quadrille_table

module Mana_source = struct
  type t =
    { object_id : int
    ; card_name : string
    ; productions : (Quadrille_core.Mana.Production.t * int * bool) list
    ; is_land : bool
    ; is_creature : bool
    ; keep_priority : int
    }
  [@@deriving sexp_of, compare, equal]
end

module Attack_assignment = struct
  type t =
    { object_id : int
    ; card_name : string
    ; power : int
    ; toughness : int
    ; vigilance : bool
    ; defender_seat : Seat.t
    ; defender_name : string
    }
  [@@deriving sexp_of, compare, equal]
end

module Macro = struct
  type t =
    | Play_land of
        { object_id : int
        ; card_name : string
        }
    | Cast_from_hand of
        { object_id : int
        ; card_name : string
        ; from_command_zone : bool
        ; tap_ids : int list
        ; targets : Target.t list
        }
    | Declare_attack of
        { assignments : Attack_assignment.t list
        ; combat_summary : string
        }
    | Resolve_top
    | Pass_priority
    | Set_auto_pass of { mode : Auto_pass.t }
    | Table_talk of { message : string }
  [@@deriving sexp_of, compare, equal]

  let describe = function
    | Play_land { card_name; _ } -> sprintf "Play land %s" card_name
    | Cast_from_hand { card_name; from_command_zone; tap_ids; _ } ->
      sprintf
        "Cast %s%s (tap %d)"
        card_name
        (if from_command_zone then " from command zone" else "")
        (List.length tap_ids)
    | Declare_attack { combat_summary; _ } -> combat_summary
    | Resolve_top -> "Resolve top of stack"
    | Pass_priority -> "Pass priority"
    | Set_auto_pass { mode } -> sprintf "Auto-pass (%s)" (Auto_pass.to_string mode)
    | Table_talk { message } -> sprintf "Say: %s" message
  ;;
end

let active_face_opt (obj : View.Visible_object.t) : Card_face.t option =
  match obj.card with
  | None -> None
  | Some card ->
    let face =
      List.nth card.faces obj.active_face
      |> Option.value
           ~default:
             { Card_face.name = card.name
             ; image_uri = None
             ; image_uri_small = None
             ; image_uri_large = None
             ; art_crop_uri = None
             ; type_line = card.type_line
             ; mana_cost = card.mana_cost
             ; oracle_text = card.oracle_text
             ; power = card.power
             ; toughness = card.toughness
             ; loyalty = card.loyalty
             }
    in
    Some face
;;

let has_haste (face : Card_face.t) =
  String.is_substring (String.lowercase face.oracle_text) ~substring:"haste"
;;

let infer_productions_for_face ~(is_land : bool) (face : Card_face.t)
  : (Quadrille_core.Mana.Production.t * int * bool) list
  =
  let module Color = Quadrille_core.Color in
  let module Prod = Quadrille_core.Mana.Production in
  let tl = String.lowercase face.type_line in
  let oracle = String.lowercase face.oracle_text in
  let is_snow = String.is_substring tl ~substring:"snow" in
  let requires_sacrifice =
    String.is_substring oracle ~substring:"sacrifice "
    && not (String.is_substring oracle ~substring:"{t}: add")
  in
  if requires_sacrifice
  then []
  else (
    let basic_colors =
      [ "plains", Color.White
      ; "island", Color.Blue
      ; "swamp", Color.Black
      ; "mountain", Color.Red
      ; "forest", Color.Green
      ]
      |> List.filter_map ~f:(fun (sub, c) ->
        if String.is_substring tl ~substring:sub then Some c else None)
    in
    let has_any_color =
      String.is_substring oracle ~substring:"any color"
      || String.is_substring oracle ~substring:"any one color"
      || String.is_substring oracle ~substring:"color in your commander"
    in
    let has_tap_add =
      String.is_substring oracle ~substring:"add "
      && (String.is_substring oracle ~substring:"{t}" || is_land)
    in
    if not (List.is_empty basic_colors)
    then (
      match basic_colors with
      | [ c ] -> [ Prod.Fixed c, 1, is_snow ]
      | cs -> [ Prod.Choice cs, 1, is_snow ])
    else if has_any_color && (is_land || has_tap_add)
    then [ Prod.Any_color, 1, is_snow ]
    else if has_tap_add
    then (
      let double_colorless = String.is_substring oracle ~substring:"add {c}{c}" in
      let single_colorless = String.is_substring oracle ~substring:"add {c}" in
      let color_syms =
        [ "{w}", Color.White
        ; "{u}", Color.Blue
        ; "{b}", Color.Black
        ; "{r}", Color.Red
        ; "{g}", Color.Green
        ]
        |> List.filter_map ~f:(fun (sym, c) ->
          if String.is_substring oracle ~substring:("add " ^ sym)
             || String.is_substring oracle ~substring:("or " ^ sym)
             || String.is_substring oracle ~substring:(sym ^ " or ")
          then Some c
          else None)
      in
      if double_colorless
      then [ Prod.Colorless, 2, is_snow ]
      else (
        match color_syms with
        | [] -> if single_colorless then [ Prod.Colorless, 1, is_snow ] else []
        | [ c ] -> [ Prod.Fixed c, 1, is_snow ]
        | cs -> [ Prod.Choice cs, 1, is_snow ]))
    else [])
;;

let source_keep_priority ~is_land ~is_creature productions =
  let module Prod = Quadrille_core.Mana.Production in
  let prod_score =
    List.fold productions ~init:0 ~f:(fun acc (prod, amount, snow) ->
      let base =
        match prod with
        | Prod.Any_color -> 100
        | Prod.Choice cs -> 40 + (List.length cs * 5)
        | Prod.Fixed _ -> 20
        | Prod.Colorless -> 10
      in
      let snow_bonus = if snow then 15 else 0 in
      let multi_bonus = if amount > 1 then 30 else 0 in
      Int.max acc (base + snow_bonus + multi_bonus))
  in
  let creature_bonus = if is_creature then 25 else 0 in
  let nonland_bonus = if not is_land then 10 else 0 in
  prod_score + creature_bonus + nonland_bonus
;;

let infer_mana_sources ~battlefield ~summoning_sick_ids : Mana_source.t list =
  List.filter_map battlefield ~f:(fun (obj : View.Visible_object.t) ->
    if obj.tapped || obj.face_down
    then None
    else (
      match obj.card, active_face_opt obj with
      | Some card, Some face ->
        let tl = String.lowercase face.type_line in
        let is_land = card.is_land || String.is_substring tl ~substring:"land" in
        let is_creature = String.is_substring tl ~substring:"creature" in
        if is_creature && Set.mem summoning_sick_ids obj.id && not (has_haste face)
        then None
        else (
          let productions = infer_productions_for_face ~is_land face in
          if List.is_empty productions
          then None
          else
            Some
              { Mana_source.object_id = obj.id
              ; card_name = face.name
              ; productions
              ; is_land
              ; is_creature
              ; keep_priority =
                  source_keep_priority ~is_land ~is_creature productions
              })
      | _ -> None))
;;

let pool_of_sources (sources : Mana_source.t list) =
  List.fold sources ~init:Quadrille_core.Mana.Pool.empty ~f:(fun acc src ->
    List.fold src.productions ~init:acc ~f:(fun p (prod, amount, snow) ->
      Quadrille_core.Mana.Pool.add ~amount ~snow prod p))
;;

let solve_mana_payment_with_reservation
      ~leave_open
      ~battlefield
      ~summoning_sick_ids
      ~mana_cost
      ~extra_generic
  : int list option
  =
  let clean_cost = String.strip mana_cost in
  if String.is_empty clean_cost
  then None
  else (
    match Quadrille_core.Mana.Cost.of_string clean_cost with
    | Error _ -> None
    | Ok base_cost ->
      let cost =
        if extra_generic > 0
        then Quadrille_core.Mana.Cost.add_generic base_cost extra_generic
        else base_cost
      in
      let leave_cost_opt =
        if List.is_empty leave_open
        then None
        else
          let syms =
            List.map leave_open ~f:(fun c ->
              sprintf "{%c}" (Quadrille_core.Color.to_char c))
            |> String.concat
          in
          Quadrille_core.Mana.Cost.of_string syms |> Result.ok
      in
      let sources = infer_mana_sources ~battlefield ~summoning_sick_ids in
      let full_pool = pool_of_sources sources in
      let x_opt =
        if Quadrille_core.Mana.Cost.has_x cost
        then (
          match Quadrille_core.Mana.Pool.max_x full_pool cost with
          | Some mx when mx >= 1 -> Some (Int.min mx 3)
          | Some _ | None -> None)
        else Some 0
      in
      match x_opt with
      | None -> None
      | Some x ->
        if not (Quadrille_core.Mana.Pool.can_pay ~x full_pool cost)
        then None
        else (
          let ordered =
            List.sort sources ~compare:(fun a b ->
              let c = Int.compare b.keep_priority a.keep_priority in
              if c <> 0 then c else Int.compare a.object_id b.object_id)
          in
          let rec prune remaining_to_try kept =
            match remaining_to_try with
            | [] -> kept
            | src :: rest ->
              let candidate =
                List.filter kept ~f:(fun s ->
                  s.Mana_source.object_id <> src.Mana_source.object_id)
              in
              if Quadrille_core.Mana.Pool.can_pay ~x (pool_of_sources candidate) cost
              then prune rest candidate
              else prune rest kept
          in
          match leave_cost_opt with
          | None ->
            let minimal_sources = prune ordered ordered in
            Some
              (List.map minimal_sources ~f:(fun s -> s.object_id)
               |> List.sort ~compare:Int.compare)
          | Some leave_cost ->
            (* Jointly partition [sources = reserved ⊔ tap_pool] so that [reserved]
               satisfies [leave_cost] AND [tap_pool] satisfies [cost]. Deduplicate
               identical production profiles at each recursion depth for speed. *)
            let produces_any_reserved (s : Mana_source.t) =
              List.exists s.productions ~f:(fun (prod, _, _) ->
                match prod with
                | Quadrille_core.Mana.Production.Any_color -> true
                | Fixed c -> List.mem leave_open c ~equal:Quadrille_core.Color.equal
                | Choice cs ->
                  List.exists cs ~f:(fun c ->
                    List.mem leave_open c ~equal:Quadrille_core.Color.equal)
                | Colorless -> false)
            in
            let res_candidates =
              List.filter ordered ~f:produces_any_reserved
            in
            let max_res_size = Int.min (List.length leave_open) (List.length res_candidates) in
            let can_pay_without reserved_ids =
              let tap_pool =
                List.filter sources ~f:(fun s -> not (Set.mem reserved_ids s.object_id))
              in
              Quadrille_core.Mana.Pool.can_pay ~x (pool_of_sources tap_pool) cost
            in
            let rec find_reserved ~k ~picked ~picked_ids ~rem =
              if Quadrille_core.Mana.Pool.can_pay ~x:0 (pool_of_sources picked) leave_cost
              then if can_pay_without picked_ids then Some picked_ids else None
              else if k <= 0
              then None
              else (
                let rec try_list seen_prods = function
                  | [] -> None
                  | (src : Mana_source.t) :: rest ->
                    if List.mem
                         seen_prods
                         src.productions
                         ~equal:[%equal: (Quadrille_core.Mana.Production.t * int * bool) list]
                    then try_list seen_prods rest
                    else (
                      match
                        find_reserved
                          ~k:(k - 1)
                          ~picked:(src :: picked)
                          ~picked_ids:(Set.add picked_ids src.object_id)
                          ~rem:rest
                      with
                      | Some _ as ok -> ok
                      | None -> try_list (src.productions :: seen_prods) rest)
                in
                try_list [] rem)
            in
            (match
               find_reserved
                 ~k:max_res_size
                 ~picked:[]
                 ~picked_ids:Int.Set.empty
                 ~rem:res_candidates
             with
             | None -> None
             | Some reserved_ids ->
               let tap_pool =
                 List.filter ordered ~f:(fun s -> not (Set.mem reserved_ids s.object_id))
               in
               let minimal_sources = prune tap_pool tap_pool in
               Some
                 (List.map minimal_sources ~f:(fun s -> s.object_id)
                  |> List.sort ~compare:Int.compare))))
;;

let solve_mana_payment ~battlefield ~summoning_sick_ids ~mana_cost ~extra_generic =
  solve_mana_payment_with_reservation
    ~leave_open:[]
    ~battlefield
    ~summoning_sick_ids
    ~mana_cost
    ~extra_generic
;;

let format_combat_summary (assignments : Attack_assignment.t list) =
  if List.is_empty assignments
  then "No attackers declared."
  else (
    let grouped =
      List.fold assignments ~init:Int.Map.empty ~f:(fun acc a ->
        Map.add_multi acc ~key:a.defender_seat ~data:a)
      |> Map.to_alist
      |> List.map ~f:(fun (_seat, items) ->
        let items = List.rev items in
        let defender_name = (List.hd_exn items).defender_name in
        let total_power =
          List.sum (module Int) items ~f:(fun a -> a.Attack_assignment.power)
        in
        let desc =
          List.map items ~f:(fun a ->
            sprintf "%s (%d/%d)" a.card_name a.power a.toughness)
          |> String.concat ~sep:", "
        in
        sprintf "%s with %s (%d total power)" defender_name desc total_power)
    in
    "Attacking " ^ String.concat ~sep:"; " grouped ^ ".")
;;

let to_commands ~seat (macro : Macro.t) : Command.t list =
  match macro with
  | Play_land { object_id; _ } ->
    [ Command.Move_object
        { object_id
        ; destination = Zone_destination.Battlefield { seat; position = None }
        ; face_down = Some false
        }
    ]
  | Cast_from_hand { object_id; tap_ids; targets; _ } ->
    let taps = List.map tap_ids ~f:(fun id -> Command.Tap { object_id = id }) in
    taps @ [ Command.Cast { object_id; targets } ]
  | Declare_attack { assignments; combat_summary } ->
    (* Group attackers by defending seat and emit one atomic [Command.Declare_attackers]
       per defender (handles non-vigilance tapping, target arrows, combat log, and
       [Table_event.Attackers_declared] VFX in a single command). *)
    let by_defender =
      List.fold assignments ~init:Int.Map.empty ~f:(fun acc a ->
        Map.add_multi acc ~key:a.defender_seat ~data:a.object_id)
      |> Map.to_alist
      |> List.map ~f:(fun (target_seat, rev_ids) ->
        Command.Declare_attackers { attacker_ids = List.rev rev_ids; target_seat })
    in
    let chat_cmd =
      if String.is_empty (String.strip combat_summary)
      then []
      else [ Command.Chat { message = combat_summary } ]
    in
    by_defender @ chat_cmd
  | Resolve_top -> [ Command.Resolve_top_of_stack ]
  | Pass_priority -> [ Command.Pass_priority ]
  | Set_auto_pass { mode } -> [ Command.Set_auto_pass { mode } ]
  | Table_talk { message } ->
    let clean = String.strip message in
    if String.is_empty clean then [] else [ Command.Chat { message = clean } ]
;;

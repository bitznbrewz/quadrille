open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

module Target = struct
  type t =
    | Player of Seat.t
    | Permanent of Ids.Card_instance_id.t
    | Stack_item of Ids.Stack_item_id.t
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Standing_yield = struct
  type t =
    | Until_my_turn
    | Until_combat
    | Wake_on_high_leverage
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Mana_constraint = struct
  type t = { leave_open : Card.Color.t list }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Legal_choice = struct
  type t =
    | Pass
    | Play_land of
        { card_id : Ids.Card_instance_id.t
        ; card_name : string
        }
    | Cast_spell of
        { card_id : Ids.Card_instance_id.t
        ; card_name : string
        ; from_command_zone : bool
        ; effective_mana_value : int
        ; target : Target.t option
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let describe = function
    | Pass -> "Pass priority"
    | Play_land { card_id; card_name } ->
      sprintf "Play land %s (%s)" card_name (Ids.Card_instance_id.to_string card_id)
    | Cast_spell { card_id; card_name; from_command_zone; effective_mana_value; target } ->
      let cz = if from_command_zone then " [Commander]" else "" in
      let tgt =
        match target with
        | None -> ""
        | Some (Player s) -> sprintf " targeting %s" (Seat.to_string s)
        | Some (Permanent id) -> sprintf " targeting %s" (Ids.Card_instance_id.to_string id)
        | Some (Stack_item id) -> sprintf " targeting %s" (Ids.Stack_item_id.to_string id)
      in
      sprintf
        "Cast %s%s (MV %d, %s)%s"
        card_name
        cz
        effective_mana_value
        (Ids.Card_instance_id.to_string card_id)
        tgt
  ;;
end

module Attack_assignment = struct
  type t =
    { attacker : Ids.Card_instance_id.t
    ; defender : Seat.t
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Block_assignment = struct
  type t =
    { blocker : Ids.Card_instance_id.t
    ; attacker : Ids.Card_instance_id.t
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Prompt_kind = struct
  type t =
    | Priority of Legal_choice.t list
    | Declare_attackers of
        { eligible_attackers : Ids.Card_instance_id.t list
        ; legal_defenders : Seat.t list
        }
    | Declare_blockers of
        { incoming_attackers : Ids.Card_instance_id.t list
        ; eligible_blockers : Ids.Card_instance_id.t list
        }
    | Choose_options of
        { header : string
        ; min_choices : int
        ; max_choices : int
        ; options : string list
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

type t =
  | Pass of { standing_yield : Standing_yield.t option }
  | Choose_legal_index of
      { index : int
      ; mana_constraint : Mana_constraint.t option
      }
  | Declare_attackers of Attack_assignment.t list
  | Declare_blockers of Block_assignment.t list
  | Choose_option_indices of int list
[@@deriving sexp, bin_io, compare, equal, hash, yojson]

module Turn_plan_step = struct
  type action = t

  type t =
    | Play_or_cast of
        { card_id : Ids.Card_instance_id.t
        ; target : Target.t option
        ; mana_constraint : Mana_constraint.t option
        }
    | Pass of { standing_yield : Standing_yield.t option }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let resolve_in_choices (step : t) (choices : Legal_choice.t list) : action option =
    match step with
    | Pass { standing_yield } ->
      if List.exists choices ~f:(function Legal_choice.Pass -> true | _ -> false)
      then Some (Pass { standing_yield })
      else None
    | Play_or_cast { card_id; target; mana_constraint } ->
      let indexed = List.mapi choices ~f:(fun i c -> i, c) in
      let exact_matches =
        List.filter_map indexed ~f:(fun (idx, choice) ->
          match choice with
          | Legal_choice.Play_land { card_id = cid; _ }
            when Ids.Card_instance_id.equal cid card_id && Option.is_none target ->
            Some idx
          | Legal_choice.Cast_spell { card_id = cid; target = c_target; _ }
            when Ids.Card_instance_id.equal cid card_id ->
            (match target with
             | Some _ ->
               if [%equal: Target.t option] target c_target then Some idx else None
             | None ->
               if Option.is_none c_target then Some idx else None)
          | _ -> None)
      in
      (match exact_matches with
       | index :: _ -> Some (Choose_legal_index { index; mana_constraint })
       | [] ->
         (* If no target was specified in the plan, allow casting ONLY when there is a
            single unambiguous legal target choice for this card_id. *)
         if Option.is_some target
         then None
         else (
           let cast_matches =
             List.filter_map indexed ~f:(fun (idx, choice) ->
               match choice with
               | Legal_choice.Cast_spell { card_id = cid; _ }
                 when Ids.Card_instance_id.equal cid card_id ->
                 Some idx
               | _ -> None)
           in
           match cast_matches with
           | [ index ] -> Some (Choose_legal_index { index; mana_constraint })
           | _ -> None))
  ;;
end

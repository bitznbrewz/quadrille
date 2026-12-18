open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
module I = Cr_engine.Inspect

let pod = lazy (Cr_rules_test.load_playgroup_pod ())
let card name = Cr_rules_test.find_pod_card (force pod) name

let catalog =
  lazy
    (Quadrille_core.Catalog.load_sexp_file "../../catalogs/edh_staples.sexp"
     |> Or_error.ok_exn)
;;

let from_catalog name =
  Quadrille_core.Catalog.find (force catalog) name
  |> Option.value_exn ~message:name
  |> Deck.oracle_card_of_catalog_entry
;;

let engine ?(active = Seat.Seat_0) ?(phase = Phase.Precombat_main) ?extra_defs () =
  let t = Cr_rules_test.make_test_engine ~decks:(force pod) ~seed:808 ?extra_defs () in
  Cr_engine.set_check_invariants t true;
  I.set_phase t ~active phase;
  List.iter (I.seats t) ~f:(fun s -> I.set_hold_priority t s true);
  t
;;

let decision t =
  match Cr_engine.advance t with
  | Needs_decision { seat; prompt; _ } ->
    I.check_hidden_info_invariant t;
    seat, prompt
  | result -> raise_s [%message "Expected decision" (result : Engine_intf.Step_result.t)]
;;

let act t seat action = Cr_engine.apply_action t seat action |> Result.ok_or_failwith
let pass t seat = act t seat (Pass { standing_yield = None })

(* Stop at every non-priority decision. Passing an unexpected prompt can make a test
   succeed with the right final state for the wrong reason. *)
let until t stop =
  let rec loop remaining =
    if remaining = 0 then failwith "Expected decision was not reached";
    match decision t with
    | seat, Priority _ when not (stop ()) ->
      pass t seat;
      loop (remaining - 1)
    | result -> result
  in
  loop 100
;;

let priority t expected =
  match decision t with
  | seat, Priority choices ->
    [%test_eq: Seat.t] expected seat;
    choices
  | _, prompt -> raise_s [%message "Expected priority" (prompt : Action.Prompt_kind.t)]
;;

let cast_index ?target choices (obj : Cr_object.t) =
  Cr_rules_test.find_choice_idx choices ~f:(function
    | Action.Legal_choice.Cast_spell { card_id; target = dst; _ } ->
      Ids.Card_instance_id.equal obj.id card_id
      && Option.equal Action.Target.equal target dst
    | _ -> false)
;;

let cast ?target t seat (obj : Cr_object.t) =
  let index =
    cast_index ?target (priority t seat) obj |> Option.value_exn ~message:(Cr_object.physical_name obj)
  in
  act t seat (Choose_legal_index { index; mana_constraint = None })
;;

let settle t =
  match until t (fun () -> List.is_empty (I.stack_entries t)) with
  | _, Priority _ -> ()
  | _, prompt -> raise_s [%message "Unexpected decision" (prompt : Action.Prompt_kind.t)]
;;

let set_reverse_face (obj : Cr_object.t) =
  let def = Cr_card_dsl.rules_for_face ~extra_defs:String.Map.empty obj.printed in
  match def.faces with
  | Transforming back -> obj.copy_of <- Some (Cr_card_dsl.Face_def.transform back obj.printed)
  | _ -> failwithf "%s has no transforming back face" def.name ()
;;

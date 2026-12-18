open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Cr_rules_test
open Activation_test
open Deck_card_test

(* setup_snarl turns on engine invariants and uses land-free opening hands. *)
module Drop = struct
  type t =
    | No_land
    | Decline
    | Ordinary
    | Snarl of { reveal : bool }
    | Shock of { pay : bool }
  [@@deriving sexp_of, enumerate]

  let card_name = function
    | No_land -> None
    | Decline | Ordinary -> Some "Forest"
    | Snarl _ -> Some "Frostboil Snarl"
    | Shock _ -> Some "Godless Shrine"
  ;;

  let enters = function
    | No_land | Decline -> false
    | Ordinary | Snarl _ | Shock _ -> true
  ;;

  let tapped = function
    | Snarl { reveal } -> not reveal
    | Shock { pay } -> not pay
    | No_land | Decline | Ordinary -> false
  ;;

  let life = function
    | No_land | Decline -> 40
    | Shock { pay = true } -> 36
    | Ordinary | Snarl _ | Shock { pay = false } -> 38
  ;;
end

(* CR 608.2n. The activated ability is still resolving. No landfall trigger
   should have reached the stack. *)
let only_pendant t =
  match I.stack_entries t with
  | [ item ] -> String.is_prefix item.card_name ~prefix:"Pendant of Prosperity ("
  | _ -> false
;;

let prepare t seat drop =
  let in_hand name = I.put_in_hand t ~owner:seat (mk_card ~types:[ Land ] name) in
  (match drop with
   | Drop.Snarl _ -> ignore (in_hand "Island" : Cr_object.t)
   | _ -> ());
  let field = Option.map (Drop.card_name drop) ~f:in_hand in
  let draw = I.put_on_top_of_library t ~owner:seat (mk_card ~types:[ Artifact ] "Draw") in
  let choose text =
    match I.pending_prompt t with
    | Some (s, Choose_options { options; _ }) when Seat.equal s seat ->
      let indices =
        List.map (Option.to_list text) ~f:(fun label ->
          List.findi options ~f:(fun _ option ->
            String.is_substring option ~substring:label)
          |> Option.value_exn ~message:label
          |> fst)
      in
      Cr_engine.apply_action t seat (Choose_option_indices indices)
      |> Result.ok_or_failwith
    | _ -> failwith ("Expected a choice for " ^ Seat.to_string seat)
  in
  let play ~before_entry =
    assert (Zone.equal draw.zone Hand);
    Option.iter field ~f:(fun obj ->
      assert (only_pendant t);
      choose
        (Some
           (match drop with
            | Decline -> "Decline"
            | _ -> Cr_object.physical_name obj));
      (match drop with
       | Snarl { reveal } ->
         assert (Zone.equal obj.zone Hand);
         before_entry ();
         choose (Option.some_if reveal "Island")
       | Shock { pay } ->
         assert (Zone.equal obj.zone Hand);
         before_entry ();
         choose (Some (if pay then "Pay 2" else "Enter tapped"))
       | No_land | Ordinary | Decline -> ());
      assert (Zone.equal obj.zone (if Drop.enters drop then Battlefield else Hand));
      assert (Bool.equal obj.tapped (Drop.tapped drop)))
  in
  draw, play
;;

let%test_unit "Pendant finishes both land choices before stacking either land trigger" =
  List.iter (List.cartesian_product Drop.all Drop.all) ~f:(fun (first, second) ->
    try
      let t = setup_snarl () in
      let pendant =
        I.put_on_battlefield
          t
          ~owner:Seat_1
          ~controller:Seat_0
          (mk_card ~types:[ Artifact ] "Pendant of Prosperity")
      in
      ignore
        (I.put_on_battlefield
           t
           ~owner:Seat_2
           (mk_card ~types:[ Enchantment ] "Polluted Bonds")
         : Cr_object.t);
      let _, controller = prepare t Seat_0 first in
      let owner_draw, owner = prepare t Seat_1 second in
      I.add_mana t Seat_0 Colorless 2;
      activate t pendant "Draw and drop land";
      I.resolve_all_stack t;
      let before_entry () =
        assert (Zone.equal owner_draw.zone Library);
        assert (only_pendant t)
      in
      if Option.is_some (Drop.card_name first) then before_entry ();
      controller ~before_entry;
      owner ~before_entry:(fun () -> assert (only_pendant t));
      let count = List.count [ first; second ] ~f:Drop.enters in
      if count = 2 then Cr_rules_test.order_triggers t Seat_2 2;
      assert (Option.is_none (I.pending_prompt t));
      assert (List.length (I.stack_entries t) = count);
      I.resolve_all_stack t;
      assert (I.life t Seat_0 = Drop.life first);
      assert (I.life t Seat_1 = Drop.life second);
      assert (I.life t Seat_2 = 40 + (2 * count));
      I.check_hidden_info_invariant t
    with
    | exn ->
      raise_s
        [%message
          "Pendant choice sequence" (first : Drop.t) (second : Drop.t) (exn : exn)])
;;

let%test_unit "Paying the last two life waits for the owner to finish Pendant" =
  let t = setup_snarl () in
  let pendant =
    I.put_on_battlefield
      t
      ~owner:Seat_1
      ~controller:Seat_0
      (mk_card ~types:[ Artifact ] "Pendant of Prosperity")
  in
  I.set_life t Seat_0 2;
  let _, controller = prepare t Seat_0 (Shock { pay = true }) in
  let _, owner = prepare t Seat_1 Ordinary in
  I.add_mana t Seat_0 Colorless 2;
  activate t pendant "Draw and drop land";
  I.resolve_all_stack t;
  controller ~before_entry:ignore;
  assert (I.life t Seat_0 = 0 && I.is_alive t Seat_0);
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  assert (I.is_alive t Seat_0);
  owner ~before_entry:ignore;
  assert (not (I.is_alive t Seat_0))
;;

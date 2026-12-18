open! Core
open Quadrille_table
open Quadrille_table_server
module S = Rules_session
module P = Protocol

let seats = lazy (Stale_action_test.seats_with "Expressive Iteration")

(* The two basic lands have equal multiplicities. Exchanging their positions preserves the
   deck and the public commander, but changes every opening hand in the selected seat,
   even after the seeded shuffle. *)
let swap_basics (setup : S.Seat_setup.t) =
  let deck = setup.deck.deck in
  let named (o : Quadrille_protocol.Card.Oracle_card.t) = o.name in
  let basic name =
    List.find_exn deck.mainboard ~f:(fun card -> String.equal name (named card))
  in
  let island = basic "Island"
  and mountain = basic "Mountain" in
  let mainboard =
    List.map deck.mainboard ~f:(fun o ->
      match named o with
      | "Mountain" -> island
      | "Island" -> mountain
      | _ -> o)
  in
  { setup with deck = { setup.deck with deck = { deck with mainboard } } }
;;

let projection t viewer =
  S.project_view_interned t ~catalog:(View.Card_catalog.create ()) ~viewer
;;

let state = Stale_action_test.state

let check (seed, hidden_seat) =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let create seats =
      S.create
        ~room_code:"visibility"
        ~seed
        ~seats
        ~on_update:(fun ~new_logs:_ -> ())
        ~on_bots_changed:ignore
        ()
      >>| Result.ok_or_failwith
    in
    let seats = force seats in
    let%bind a = create seats in
    let%bind b =
      create
        (List.mapi seats ~f:(fun i seat ->
           if i = hidden_seat then swap_basics seat else seat))
    in
    let both f = List.iter [ a; b ] ~f in
    let compare_views () =
      List.iter
        [ Viewer.Spectator; Seat 0; Seat (3 - hidden_seat) ]
        ~f:(fun viewer ->
          [%test_eq: View.t * Card_catalog_entry.t list]
            (projection a viewer)
            (projection b viewer);
          [%test_eq: P.Rules_state_view.t] (state a viewer) (state b viewer);
          [%test_eq: Visible_log_entry.t list]
            (S.full_log_for_viewer a viewer)
            (S.full_log_for_viewer b viewer))
    in
    let apply seat action =
      let id t = Option.value_exn (state t (Seat seat)).decision_id in
      [%test_eq: int] (id a) (id b);
      both (fun t ->
        S.apply_human_action t ~seat ~decision_id:(id t) action |> Result.ok_or_failwith)
    in
    Monitor.protect
      ~finally:(fun () ->
        both S.close;
        return ())
      (fun () ->
        let private_view t = projection t (Seat hidden_seat) in
        assert (
          not
            ([%equal: View.t * Card_catalog_entry.t list]
               (private_view a)
               (private_view b)));
        List.iter [ 0; 1; 2 ] ~f:(fun seat ->
          let hold = seat <> hidden_seat || seed mod 2 = 0 in
          both (fun t -> S.set_hold_priority t ~seat hold |> Result.ok_or_failwith);
          compare_views ();
          apply seat (Choose_option_indices { indices = [ 0 ] }));
        let rec trace remaining =
          let%bind () = S.advance_until_human_or_done a in
          let%bind () = S.advance_until_human_or_done b in
          compare_views ();
          let seat = Option.value_exn (state a Spectator).awaiting_seat in
          let response t : P.Rules_action.t =
            match (state t (Seat seat)).pending_prompt with
            | Some (Priority _) -> Pass { standing_yield = None }
            | Some (Declare_attackers _) -> Declare_attackers { assignments = [] }
            | Some (Declare_blockers _) -> Declare_blockers { assignments = [] }
            | prompt ->
              raise_s [%message "Unexpected decision" (prompt : P.Rules_prompt.t option)]
          in
          [%test_eq: P.Rules_action.t] (response a) (response b);
          if remaining = 0
          then return ()
          else (
            apply seat (response a);
            trace (remaining - 1))
        in
        trace 12))
;;

let%test_unit "Law 4. Spectator views, catalogs, public logs and prompt timing are \
               invariant under hidden permutations"
  =
  let open Quickcheck in
  let generator = Generator.both (Int.gen_incl 0 10000) (Int.gen_incl 1 2) in
  let shrinker =
    Shrinker.create (fun (seed, hidden_seat) ->
      Sequence.of_list
        ((if seed > 0 then [ seed / 2, hidden_seat ] else [])
         @ if hidden_seat = 2 then [ seed, 1 ] else []))
  in
  test
    ~seed:(`Deterministic "spectator projections")
    ~trials:16
    ~shrinker
    ~sexp_of:[%sexp_of: int * int]
    generator
    ~f:check
;;

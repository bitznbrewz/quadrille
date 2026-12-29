open! Core
open Quadrille_table

let create () =
  State.create ~seed:42 ~player_names:[ "Alice"; "Bob" ]
  |> Or_error.ok_exn
  |> History.create
;;

let apply h ~actor cmd = History.apply h ~actor cmd |> Or_error.ok_exn
let ids entries = List.map entries ~f:(fun (e : Log_entry.t) -> e.id)

let%test_unit "history keeps command batches chronological and private across chat and \
               undo"
  =
  let h, pass =
    apply (create ()) ~actor:0 (Set_auto_pass { mode = Until_stack_changes })
  in
  [%test_eq: int list] [ 1; 2 ] (ids pass);
  let loaded, opening =
    apply
      h
      ~actor:0
      (Load_deck
         { commanders = []
         ; mainboard = [ Card_ref.simple "Secret card" ]
         ; shuffle_and_draw_opening = true
         })
  in
  [%test_eq: int list] [ 3; 4 ] (ids opening);
  let chatted, chat = apply loaded ~actor:1 (Chat { message = "Please undo" }) in
  [%test_eq: int] (History.undo_depth loaded) (History.undo_depth chatted);
  let undone, undo = History.undo chatted ~actor:1 |> Or_error.ok_exn in
  [%test_eq: State.t] (History.state h) (History.state undone);
  let expected = pass @ opening @ chat @ undo in
  [%test_eq: int list] [ 1; 2; 3; 4; 5; 6 ] (ids expected);
  [%test_eq: Log_entry.t list] expected (History.full_log undone);
  [%test_eq: Log_entry.t list] (pass @ opening) (History.full_log loaded);
  List.iter [ Viewer.Seat 0; Seat 1; Spectator ] ~f:(fun viewer ->
    let visible = History.log_for_viewer undone viewer in
    [%test_eq: Visible_log_entry.t list]
      (List.map expected ~f:(fun entry -> Log_entry.for_viewer entry viewer))
      visible;
    [%test_eq: bool]
      (Viewer.equal viewer (Seat 0))
      (List.exists visible ~f:(fun e ->
         String.is_substring e.text ~substring:"Secret card"));
    assert (
      String.is_substring
        (List.last_exn visible).text
        ~substring:"hidden information to Alice"))
;;

let%test_unit "a position change shares the log and consumes no ID" =
  let h, logs =
    apply
      (create ())
      ~actor:0
      (Create_token { card = Card_ref.token ~name:"Bear" (); count = 1; position = None })
  in
  let token =
    State.objects_in_zone (History.state h) (Zone.Battlefield 0) |> List.hd_exn
  in
  let moved, delta, events =
    History.apply_with_events
      h
      ~actor:0
      (Move_position { object_id = token.id; position = { x = 1.; y = 2. } })
    |> Or_error.ok_exn
  in
  [%test_eq: Log_entry.t list] [] delta;
  [%test_eq: Table_event.t list] [] events;
  assert (phys_equal h.log moved.log);
  [%test_eq: int] h.next_log_id moved.next_log_id;
  [%test_eq: Log_entry.t list] logs (History.full_log moved)
;;

let%test_unit "history codecs use the original chronological record" =
  let h, life = apply (create ()) ~actor:0 (Adjust_life { seat = 0; delta = -1 }) in
  let h, chat = apply h ~actor:1 (Chat { message = "OK" }) in
  let log = life @ chat in
  let json =
    `Assoc
      [ "current", State.yojson_of_t h.current
      ; "undo_stack", `List (List.map h.undo_stack ~f:History.Undo_frame.yojson_of_t)
      ; "log", `List (List.map log ~f:Log_entry.yojson_of_t)
      ; "version", `Int h.version
      ; "next_log_id", `Int h.next_log_id
      ]
  in
  [%test_eq: string]
    (Yojson.Safe.to_string json)
    (Yojson.Safe.to_string (History.yojson_of_t h));
  let decoded = History.t_of_yojson json in
  assert (History.equal h decoded);
  [%test_eq: int] 0 (History.compare h decoded);
  [%test_eq: Sexp.t]
    [%sexp
      { current = (h.current : State.t)
      ; undo_stack = (h.undo_stack : History.Undo_frame.t list)
      ; log : Log_entry.t list
      ; version = (h.version : int)
      ; next_log_id = (h.next_log_id : int)
      }]
    (History.sexp_of_t h)
;;

let%test_unit "history compares oldest first, including prefixes and conflicting \
               differences"
  =
  let h = create () in
  let samples =
    [ []; [ "a" ]; [ "b" ]; [ "a"; "z" ]; [ "b"; "a" ]; [ "a"; "z"; "c" ] ]
    |> List.map ~f:(fun messages ->
      let log =
        List.mapi messages ~f:(fun i message ->
          Log_entry.make ~id:(i + 1) ~kind:Chat message)
      in
      log, { h with log = History.Log.of_list log })
  in
  List.iter samples ~f:(fun (a, ha) ->
    List.iter samples ~f:(fun (b, hb) ->
      [%test_eq: int] (List.compare Log_entry.compare a b) (History.compare ha hb);
      [%test_eq: bool] (List.equal Log_entry.equal a b) (History.equal ha hb)))
;;

let restored_history n =
  let original =
    List.init n ~f:(fun i -> Log_entry.make ~id:(i + 1) ~kind:Chat "Hello")
  in
  let h =
    History.restore
      ~state:(History.state (create ()))
      ~log:original
      ~version:n
      ~next_log_id:(n + 1)
  in
  h, original
;;

let%test_unit "a large restored history supports independent appends and fresh IDs" =
  let n = 25_000 in
  let h, original = restored_history n in
  assert (not (History.can_undo h));
  let a, first = apply h ~actor:0 (Chat { message = "First branch" }) in
  let b, second = apply h ~actor:1 (Chat { message = "Second branch" }) in
  [%test_eq: int list] [ n + 1 ] (ids first);
  [%test_eq: int list] [ n + 1 ] (ids second);
  [%test_eq: Log_entry.t list] original (History.full_log h);
  [%test_eq: Log_entry.t list] (original @ first) (History.full_log a);
  [%test_eq: Log_entry.t list] (original @ second) (History.full_log b)
;;

let%test_unit "appending a fixed batch does not allocate in proportion to prior log size" =
  let measure n =
    let h, _ = restored_history n in
    let before = Gc.allocated_bytes () in
    let h, _ = apply h ~actor:0 (Set_auto_pass { mode = Until_stack_changes }) in
    let h, _ = apply h ~actor:0 (Adjust_life { seat = 0; delta = -1 }) in
    let h, _ = apply h ~actor:1 (Chat { message = "Undo" }) in
    let h, _ = apply h ~actor:0 Undo in
    let bytes = Gc.allocated_bytes () -. before in
    [%test_eq: int] (n + 6) h.next_log_id;
    bytes
  in
  let small = measure 10 in
  let large = measure 25_000 in
  assert (Float.(large < 2. *. small))
;;

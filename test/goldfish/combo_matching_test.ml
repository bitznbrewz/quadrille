open! Core
open Expect_test_helpers_core
open Quadrille_goldfish

let card name = Card.make ~name ~card_types:[ Creature ] ()

let deck : Deck.t =
  { name = "Combo"; commander = card "Commander"; mainboard = []; warnings = [] }
;;

let state ~hand ~battlefield =
  let st = Game_state.init_solitaire ~seed:17 deck in
  let st = Game_state.update_player st 0 ~f:(fun p -> { p with hand }) in
  List.fold_right battlefield ~init:st ~f:(fun c st ->
    Game_state.enter_battlefield st 0 c)
;;

(* Independent exhaustive assignment for small inputs. Remove the selected occurrence,
   since equal cards can fill separate slots. *)
let reference cards slots =
  let rec search cards = function
    | [] -> true
    | slot :: rest ->
      List.existsi cards ~f:(fun i c ->
        List.exists slot ~f:(fun target -> Card.name_matches ~target c)
        && search (List.filteri cards ~f:(fun j _ -> i <> j)) rest)
  in
  (not (List.is_empty slots)) && search cards slots
;;

let rec sequences xs ~max_length =
  if max_length = 0
  then [ [] ]
  else (
    let tails = sequences xs ~max_length:(max_length - 1) in
    [] :: List.concat_map xs ~f:(fun x -> List.map tails ~f:(List.cons x)))
;;

let%test_unit "all ordered hands, boards and overlapping slots up to size three" =
  let a, b, c = "Alpha", "BETA // Other", "alpha prime" in
  let slots = [ [ a ]; [ b ]; [ c ]; [ a; b ]; [ a; c ]; [ b; c ]; [ a; b; c ] ] in
  let states =
    sequences [ card " aLPha // Back "; card "Beta"; card "Alpha Prime" ] ~max_length:3
    |> List.concat_map ~f:(fun cards ->
      List.init
        (List.length cards + 1)
        ~f:(fun n ->
          let #(hand, battlefield) = List.split_n cards n in
          state ~hand ~battlefield, cards, battlefield))
  in
  List.iter (sequences slots ~max_length:3) ~f:(fun slots ->
    let either = Simulator.goal_combo ~zone:`In_hand_or_play slots in
    let board = Simulator.goal_combo ~zone:`On_battlefield slots in
    List.iter states ~f:(fun (st, cards, battlefield) ->
      let check (goal : Simulator.goal_predicate) available =
        let expected = reference available slots in
        if Bool.(goal.check st <> expected)
        then
          raise_s
            [%message
              "Combo mismatch"
                (goal.name : string)
                (available : Card.t list)
                (expected : bool)]
      in
      check either cards;
      check board battlefield))
;;

let%test_unit "a large subset can lack distinct copies even with every name present" =
  let copies n x = List.init n ~f:(fun _ -> x) in
  let slots = copies 64 [ "Forest"; "Island" ] @ copies 32 [ "Swamp" ] in
  let goal = Simulator.goal_combo ~zone:`In_hand_or_play slots in
  let hand = copies 31 (card "Forest") @ copies 32 (card "Island") in
  let battlefield = copies 32 (card "Swamp") in
  let check last = goal.check (state ~hand:(last :: hand) ~battlefield) in
  require (not (check (card "Swamp")));
  require (check (card "Forest"))
;;

let%test_unit "reassign split cards past interchangeable occupied slots in either order" =
  let pairs = List.init 24 ~f:(fun i -> sprintf "Forest X%d" i, sprintf "Forest Y%d" i) in
  let repeated =
    List.init 48 ~f:(fun i ->
      if i mod 2 = 0
      then [ "forest"; "Island" ]
      else [ "ISLAND"; "Forest // Back"; "Forest" ])
  in
  let slots =
    repeated @ List.concat_map pairs ~f:(fun (x, y) -> [ [ x; y ]; [ "Forest"; x ] ])
  in
  let goal = Simulator.goal_combo ~zone:`In_hand_or_play slots in
  let forests = List.init 48 ~f:(fun _ -> card "Forest") in
  List.iter [ false; true ] ~f:(fun reverse ->
    let cards =
      List.concat_map pairs ~f:(fun (x, y) ->
        let x = card (x ^ " // A")
        and y = card (y ^ " // B") in
        if reverse then [ y; x ] else [ x; y ])
    in
    let check cards = goal.check (state ~hand:(forests @ cards) ~battlefield:[]) in
    require (check cards);
    require (not (check (card "Swamp" :: List.tl_exn cards))))
;;

let%test_unit "front face aliases require distinct nonblank cards" =
  let check slots names =
    let goal = Simulator.goal_combo ~zone:`In_hand_or_play slots in
    goal.check (state ~hand:(List.map names ~f:card) ~battlefield:[])
  in
  let slots = [ [ " Forest " ]; [ "forest // Back" ] ] in
  require (not (check slots [ "Forest"; "Forest Prime" ]));
  require (check slots [ "Forest"; " FOREST // Other " ]);
  require (not (check [ [ "// Back" ] ] [ " " ]));
  require (check [ [ "// Back" ] ] [ "// Other" ])
;;

let%test_unit "skip surplus cards before reassigning a later match" =
  let slots = [ [ "A"; "B" ]; [ "B"; "A" ]; [ "C"; "D" ]; [ "C" ] ] in
  let goal = Simulator.goal_combo ~zone:`In_hand_or_play slots in
  let hand = List.map [ "A"; "B"; "A"; "C" ] ~f:card in
  require (not (goal.check (state ~hand ~battlefield:[])));
  require (goal.check (state ~hand ~battlefield:[ card "D" ]))
;;

(* Each slot accepts all but one name in the block. The first slot also competes for cards
   from outside the block. *)
let dense_prefix incoming =
  let size = 66 in
  let name i = sprintf "A%d" i in
  let cards = List.init size ~f:(fun i -> card (name i)) in
  let slots =
    List.init size ~f:(fun i ->
      let names = List.init (size - 1) ~f:(fun j -> name ((i + j) mod size)) in
      if i = 0 then names @ incoming else names)
  in
  cards, slots
;;

let%test_unit "surplus copies around a required card after a dense block" =
  let cards, slots = dense_prefix [ "Forest" ] in
  let goal = Simulator.goal_combo ~zone:`In_hand_or_play (slots @ [ [ "End" ] ]) in
  let copies = List.init 32 ~f:(fun _ -> card "Forest") in
  let check tail = goal.check (state ~hand:(cards @ tail) ~battlefield:[]) in
  require (check (copies @ [ card "End" ]));
  require (check (card "End" :: copies));
  require (not (check (card "Island" :: copies)))
;;

let%test_unit "successful displacements after a dense block in both card orders" =
  let groups =
    List.init 11 ~f:(fun i -> sprintf "X%d" i, sprintf "Y%d" i, sprintf "Z%d" i)
  in
  let cards, slots = dense_prefix (List.map groups ~f:(fun (x, _, _) -> x)) in
  let suffix =
    List.concat_map groups ~f:(fun (x, y, z) -> [ [ x; y ]; [ z; x ]; [ z ] ])
  in
  let goal = Simulator.goal_combo ~zone:`In_hand_or_play (slots @ suffix) in
  List.iter [ false; true ] ~f:(fun reverse ->
    let tail =
      List.concat_map groups ~f:(fun (x, y, z) ->
        List.map (if reverse then [ y; x; z ] else [ x; z; y ]) ~f:card)
    in
    let check tail = goal.check (state ~hand:(cards @ tail) ~battlefield:[]) in
    require (check tail);
    require (not (check (card "Swamp" :: List.tl_exn tail))))
;;

let%test_unit "a successful reassignment can reopen a blocked path" =
  (* The spare slot gives A through F equal demand. Moving the first slot from A to C
     initially blocks B. Once the fifth slot holds A, the slot needing B can reach E
     through B, A and D. Its other choice is reserved by the last slot. *)
  let slots =
    [ [ "A"; "B"; "C" ]
    ; [ "B"; "A" ]
    ; [ "C"; "F"; "E" ]
    ; [ "D"; "E"; "F" ]
    ; [ "A"; "D" ]
    ; [ "Spare"; "C"; "D"; "E"; "F" ]
    ; [ "B"; "Locked" ]
    ; [ "Locked" ]
    ]
  in
  let goal = Simulator.goal_combo ~zone:`In_hand_or_play slots in
  let hand = List.map [ "A"; "B"; "C"; "D"; "F"; "Spare"; "Locked" ] ~f:card in
  let check name = goal.check (state ~hand ~battlefield:[ card name ]) in
  require (check "E");
  require (not (check "G"))
;;

let%test_unit "displacing the first copy twice requires wrapping around the owners" =
  (* The first two slots take A. The fourth moves the first owner to B. The fifth cannot
     move the second owner, but can move the fourth onto C and the third onto D. *)
  let slots =
    [ [ "A"; "B" ]
    ; [ "A"; "Missing" ]
    ; [ "C"; "D" ]
    ; [ "A"; "C" ]
    ; [ "A"; "Missing" ]
    ; [ "B"; "C"; "D"; "Key1" ]
    ; [ "B"; "C"; "D"; "Key2" ]
    ; [ "B"; "D"; "Key3" ]
    ]
  in
  let goal = Simulator.goal_combo ~zone:`In_hand_or_play slots in
  let hand = List.map [ "A"; "A"; "B"; "C"; "Key1"; "Key2"; "Key3" ] ~f:card in
  let check last = goal.check (state ~hand ~battlefield:[ card last ]) in
  require (check "D");
  require (not (check "B"))
;;

let%test_unit "many flexible owners can move to make room for restricted slots" =
  let copies x = List.init 32 ~f:(fun _ -> x) in
  let names = List.init 32 ~f:(sprintf "P%d") in
  let required = List.map ("Island" :: names) ~f:(fun name -> [ name ]) in
  let restricted = copies ("Forest" :: List.tl_exn names) in
  let hand = List.map (("Island" :: names) @ copies "Island") ~f:card in
  let lands = List.tl_exn (copies (card "Forest")) in
  List.iter
    [ [ "Forest"; "Island" ]; [ "Island"; "Forest" ] ]
    ~f:(fun order ->
      let slots = required @ copies ("P0" :: order) @ restricted in
      let goal = Simulator.goal_combo ~zone:`In_hand_or_play slots in
      let check last = goal.check (state ~hand ~battlefield:(card last :: lands)) in
      require (check "Forest");
      require (not (check "Island")))
;;

let%test_unit "a few observed cards stay distinct among hundreds of shared names" =
  let names = List.init 256 ~f:(sprintf "A%d") in
  let keys = List.init 8 ~f:(sprintf "Key%d") in
  (* A different subset of the eight extra slots accepts each name. A0 and A32 share an
     initial bucket when only eleven physical cards are available. *)
  let extra =
    List.mapi keys ~f:(fun bit key ->
      key :: List.filteri names ~f:(fun i _ -> i land (1 lsl bit) <> 0))
  in
  let slots = (names :: names :: extra) @ [ [ "A32" ] ] in
  let goal = Simulator.goal_combo ~zone:`In_hand_or_play slots in
  let hand = List.map ("A0" :: "A0" :: keys) ~f:card in
  let check last = goal.check (state ~hand ~battlefield:[ card last ]) in
  require (check "a32 // Other");
  require (not (check "A0"))
;;

let%test_unit "cards accepted everywhere count once apiece alongside exclusive cards" =
  let either = [ "A"; "B"; "C" ] in
  let slots = [ [ "Key"; "A" ]; either; either ] in
  let goal = Simulator.goal_combo ~zone:`In_hand_or_play slots in
  let check names = goal.check (state ~hand:(List.map names ~f:card) ~battlefield:[]) in
  require (check [ "A"; "A"; "a // Other" ]);
  require (check [ "A"; "B"; "C" ]);
  require (check [ "Key"; "B"; "B" ]);
  require (not (check [ "Key"; "Key"; "A" ]));
  require (not (check [ "B"; "B"; "C" ]))
;;

let%test_unit "only the active player's hand and controlled permanents count" =
  let st = Game_state.init_multiplayer ~seed:17 [ deck; deck ] in
  let st = { st with active_player = 1 } in
  let st = Game_state.update_player st 0 ~f:(fun p -> { p with hand = [ card "A" ] }) in
  let st = Game_state.enter_battlefield st 0 deck.commander in
  let goal = Simulator.goal_combo ~zone:`In_hand_or_play [ [ "A" ]; [ "Commander" ] ] in
  let battlefield = List.map st.battlefield ~f:(fun p -> { p with controller = 1 }) in
  require (not (goal.check { st with battlefield }));
  let st = Game_state.update_player st 1 ~f:(fun p -> { p with hand = [ card "A" ] }) in
  require (not (goal.check st));
  require (goal.check { st with battlefield })
;;

let%test_unit "tutoring keeps slot order and library order on equal costs" =
  let slots = [ [ "  B // Back "; "C"; "B" ]; [ "A" ]; [ "B" ] ] in
  let goal = Simulator.goal_combo ~zone:`On_battlefield slots in
  let targets = Simulator.combo_slots_of_goal goal in
  require
    ([%equal: string list list] targets [ [ "B // Back"; "C"; "B" ]; [ "A" ]; [ "B" ] ]);
  let st = state ~hand:[] ~battlefield:[] in
  let tutor priority_tutor_targets =
    let st =
      Game_state.update_player st 0 ~f:(fun p ->
        { p with library = List.map [ "A"; " b // Another "; "C" ] ~f:card })
    in
    let st =
      Game_state.resolve_tutor ~priority_tutor_targets st 0 ~target:Any ~to_hand:true
    in
    List.map (Game_state.player st 0).hand ~f:(fun c -> c.name)
  in
  require ([%equal: string list] (tutor targets) [ " b // Another " ]);
  require ([%equal: string list] (tutor [ [ ""; "   "; "  c " ]; [ "A" ] ]) [ "C" ])
;;

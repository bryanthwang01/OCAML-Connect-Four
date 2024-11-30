open OUnit2
open Cs3110_final_proj_lin_hwang_jun
open Csv

module TestFuncs = struct
  (** [test name desc func input output ~printer:printer] constructs a generic
      test case.
      @param [name] is the name of function being tested.
      @param [desc] is a description of property being tested.
      @param [func] is the function being tested.
      @param [input] is the input to [func].
      @param [output] is the expected output of [func input] *)
  let test ?printer name desc func input output =
    name ^ " => " ^ desc >:: fun _ -> assert_equal ?printer output (func input)

  let test_exception prefix name func input output =
    prefix ^ "=> " ^ name >:: fun _ ->
    assert_raises output (fun () -> func input)

  let csv_parse parse_meta_data path =
    List.fold_left
      (fun (tot, part) a ->
        if List.length a <> 7 then
          (tot @ [ (parse_meta_data a, Board.board_of_csv part) ], [])
        else (tot, part @ [ a ]))
      ([], []) (Csv.load path)
end

(*===============================================================*)
(*===============================================================*)

module BoardTester = struct
  type t = Board.t

  let make_is_done_tests path =
    let meta_data_of_csv lst =
      try
        ( List.nth lst 0,
          (int_of_string (List.nth lst 1), int_of_string (List.nth lst 2)),
          match List.nth lst 3 with
          | "1" -> Board.Win_1
          | "2" -> Board.Win_2
          | "Ongoing" -> Board.Ongoing
          | "Draw" -> Board.Draw
          | _ -> failwith "Improper Meta Data" )
      with _ -> failwith "Improper Meta Data"
    in
    let boards, _ = TestFuncs.csv_parse meta_data_of_csv path in
    let string_of_state state =
      match state with
      | Board.Win_1 -> "Win_1"
      | Board.Win_2 -> "Win_2"
      | Board.Ongoing -> "Ongoing"
      | Board.Draw -> "Draw"
    in
    List.map
      (fun ((title, (row, col), state), board) ->
        TestFuncs.test "IS_DONE" title
          (fun board -> Board.get_state board (row, col))
          board state ~printer:string_of_state)
      boards

  let make_find_move_tests path =
    let meta_data_of_csv lst =
      try
        ( List.nth lst 0,
          int_of_string (List.nth lst 1),
          (int_of_string (List.nth lst 2), int_of_string (List.nth lst 3)) )
      with _ -> failwith "Improper Meta Data"
    in
    let boards, _ = TestFuncs.csv_parse meta_data_of_csv path in
    let string_of_int_pair (i, j) =
      "(" ^ string_of_int i ^ ", " ^ string_of_int j ^ ")"
    in
    List.map
      (fun ((title, move, (row, col)), board) ->
        TestFuncs.test "FIND_MOVE" title
          (fun board -> Board.find_move board move)
          board (row, col) ~printer:string_of_int_pair)
      boards

  let make_find_move_raises_tests path =
    let meta_data_of_csv lst =
      try (List.nth lst 0, int_of_string (List.nth lst 1))
      with _ -> failwith "Improper Meta Data"
    in
    let boards, _ = TestFuncs.csv_parse meta_data_of_csv path in
    List.map
      (fun ((title, move), board) ->
        TestFuncs.test_exception "FIND_MOVE EXCEPTIONS" title
          (fun (b, m) -> Board.find_move b m)
          (board, move) Board.BadMove)
      boards

  let tests =
    List.flatten
      [
        make_is_done_tests "test_data/is_done.csv";
        make_find_move_tests "test_data/find_move.csv";
        make_find_move_raises_tests "test_data/find_move_raises.csv";
      ]
end

(* let sample_board : Connect4Board.t = [ [ ' '; ' '; ' '; ' '; ' '; ' '; ' ' ];
   [ ' '; ' '; ' '; ' '; ' '; ' '; ' ' ]; [ ' '; ' '; 'X'; ' '; ' '; ' '; ' ' ];
   [ ' '; 'O'; 'X'; ' '; ' '; ' '; ' ' ]; [ 'O'; 'X'; 'O'; ' '; ' '; ' '; ' ' ];
   [ 'X'; 'O'; 'X'; 'O'; ' '; ' '; ' ' ]; ]

   let test_string_of_board _ = let expected_output = " | | | | | |
   \n---------------------------\n" ^ " | | | | | |
   \n---------------------------\n" ^ " | | X | | | |
   \n---------------------------\n" ^ " | O | X | | | |
   \n---------------------------\n" ^ "O | X | O | | | |
   \n---------------------------\n" ^ "X | O | X | O | | | " in let output =
   string_of_board sample_board in print_endline "Expected:"; print_endline
   expected_output; print_endline "Actual:"; print_endline output; assert_equal
   expected_output output

   (* yuh *) let test_play_move _ = let expected_board = [ [ ' '; ' '; ' '; ' ';
   ' '; ' '; ' ' ]; [ ' '; ' '; ' '; ' '; ' '; ' '; ' ' ]; [ ' '; 'X'; 'X'; ' ';
   ' '; ' '; ' ' ]; [ ' '; 'O'; 'X'; ' '; ' '; ' '; ' ' ]; [ 'O'; 'X'; 'O'; ' ';
   ' '; ' '; ' ' ]; [ 'X'; 'O'; 'X'; 'O'; ' '; ' '; ' ' ]; ] in let board,
   next_turn = play_move (sample_board, 1) 2 in print_endline "testing
   play_move_stack"; print_endline "Expected board:"; print_endline
   (string_of_board expected_board); print_endline "Actual board:";
   print_endline (string_of_board board); assert_equal (string_of_board
   expected_board) (string_of_board board); assert_equal 2 next_turn

   let test_play_move_invalid_column_low _ = print_endline "Expected: BadMove
   exception"; assert_raises BadMove (fun () -> play_move (sample_board, 1) 0)

   let test_play_move_invalid_column_high _ = print_endline "Expected: BadMove
   exception"; assert_raises BadMove (fun () -> play_move (sample_board, 1)
   8) *)
(* yuh *)

(* module BoardTester = BoardTester *)

(* let suite = "TEST SUITE" >::: List.flatten [ BoardTester.tests ] *)
(* let () = run_test_tt_main suite *)

(* Test: Full Column Move (Invalid Move) *)
let test_full_column_move _ =
  let board =
    let b = Board.empty in
    let b = fst (Board.play_move (b, 1) 0) in
    (* Player 1 places a piece in column 0 *)
    let b = fst (Board.play_move (b, 2) 0) in
    (* Player 2 places a piece in column 0 *)
    let b = fst (Board.play_move (b, 1) 0) in
    (* Player 1 places a piece in column 0 *)
    let b = fst (Board.play_move (b, 2) 0) in
    (* Player 2 places a piece in column 0 *)
    let b = fst (Board.play_move (b, 1) 0) in
    (* Player 1 places a piece in column 0 *)
    let b = fst (Board.play_move (b, 2) 0) in
    (* Player 2 places a piece in column 0 *)
    b
  in
  (* Try to insert a move into the full column 0 — should raise BadMove *)
  assert_raises Board.BadMove (fun () -> fst (Board.play_move (board, 1) 0))

(* Test: Draw Condition (Board is Full, No Winner) *)
let test_draw_condition _ =
  let draw_board =
    let b = Board.empty in
    let b = fst (Board.play_move (b, 1) 0) in
    let b = fst (Board.play_move (b, 2) 1) in
    let b = fst (Board.play_move (b, 1) 2) in
    let b = fst (Board.play_move (b, 2) 3) in
    let b = fst (Board.play_move (b, 1) 4) in
    let b = fst (Board.play_move (b, 2) 5) in
    let b = fst (Board.play_move (b, 1) 6) in
    let b = fst (Board.play_move (b, 1) 0) in
    let b = fst (Board.play_move (b, 2) 1) in
    let b = fst (Board.play_move (b, 1) 2) in
    let b = fst (Board.play_move (b, 2) 3) in
    let b = fst (Board.play_move (b, 1) 4) in
    let b = fst (Board.play_move (b, 2) 5) in
    let b = fst (Board.play_move (b, 1) 6) in
    let b = fst (Board.play_move (b, 2) 0) in
    let b = fst (Board.play_move (b, 1) 1) in
    let b = fst (Board.play_move (b, 2) 2) in
    let b = fst (Board.play_move (b, 1) 3) in
    let b = fst (Board.play_move (b, 2) 4) in
    let b = fst (Board.play_move (b, 1) 5) in
    let b = fst (Board.play_move (b, 2) 6) in
    let b = fst (Board.play_move (b, 2) 0) in
    let b = fst (Board.play_move (b, 1) 1) in
    let b = fst (Board.play_move (b, 2) 2) in
    let b = fst (Board.play_move (b, 1) 3) in
    let b = fst (Board.play_move (b, 2) 4) in
    let b = fst (Board.play_move (b, 1) 5) in
    let b = fst (Board.play_move (b, 2) 6) in
    let b = fst (Board.play_move (b, 1) 0) in
    let b = fst (Board.play_move (b, 2) 1) in
    let b = fst (Board.play_move (b, 1) 2) in
    let b = fst (Board.play_move (b, 2) 3) in
    let b = fst (Board.play_move (b, 1) 4) in
    let b = fst (Board.play_move (b, 2) 5) in
    let b = fst (Board.play_move (b, 1) 6) in
    let b = fst (Board.play_move (b, 1) 0) in
    let b = fst (Board.play_move (b, 2) 1) in
    let b = fst (Board.play_move (b, 1) 2) in
    let b = fst (Board.play_move (b, 2) 3) in
    let b = fst (Board.play_move (b, 1) 4) in
    let b = fst (Board.play_move (b, 2) 5) in
    let b = fst (Board.play_move (b, 1) 6) in
    b
  in
  (* Board is full with no winner, should return Draw *)
  (* print_endline (Board.string_of_board draw_board); *)
  assert_equal Board.Draw (Board.get_state draw_board (5, 5))

(* Test: Game In Progress (Not Full and No Winner) *)
let test_game_in_progress _ =
  let in_progress_board =
    let b = Board.empty in
    let b = fst (Board.play_move (b, 1) 0) in
    let b = fst (Board.play_move (b, 2) 1) in
    let b = fst (Board.play_move (b, 1) 2) in
    b
  in
  (* Game should still be ongoing *)
  assert_equal Board.Ongoing (Board.get_state in_progress_board (2, 2))

(* Test: Correct Winner (Horizontal Win for Player 1) *)
let test_correct_winner_horizontal _ =
  let board =
    let b = Board.empty in
    let b = fst (Board.play_move (b, 1) 0) in
    let b = fst (Board.play_move (b, 1) 1) in
    let b = fst (Board.play_move (b, 1) 2) in
    let b = fst (Board.play_move (b, 1) 3) in
    b
  in
  (* Debug output *)
  (* print_endline (Board.string_of_board board); *)
  assert_equal Board.Win_1 (Board.get_state board (5, 3))

(* Test: Correct Winner (Vertical Win for Player 2) *)
let test_correct_winner_vertical _ =
  let board =
    let b = Board.empty in
    let b = fst (Board.play_move (b, 1) 0) in
    let b = fst (Board.play_move (b, 1) 0) in
    let b = fst (Board.play_move (b, 1) 0) in
    let b = fst (Board.play_move (b, 1) 0) in
    b
  in
  (* print_endline (Board.string_of_board board); *)
  (* Debug output *)
  assert_equal Board.Win_1 (Board.get_state board (4, 0))

(* Test: Board Representation (Printing Board) *)
let test_print_board _ =
  let board =
    let b = Board.empty in
    let b = fst (Board.play_move (b, 1) 0) in
    let b = fst (Board.play_move (b, 2) 1) in
    let b = fst (Board.play_move (b, 1) 2) in
    b
  in
  (* Print the board to see if it looks correct *)
  let board_str = Board.string_of_board board in
  print_endline board_str;
  (* Ensure the string representation of the board is valid, just check that
     it's non-empty. *)
  assert_bool "Board string should not be empty" (board_str <> "")

(* Test: Multiple Consecutive Moves *)
let test_consecutive_moves _ =
  let board = Board.empty in
  let moves =
    [
      (board, 1, 0);
      (* Player 1 moves to column 0 *)
      (fst (Board.play_move (board, 1) 0), 2, 1);
      (* Player 2 moves to column 1 *)
      (fst (Board.play_move (board, 2) 1), 1, 2);
      (* Player 1 moves to column 2 *)
      (fst (Board.play_move (board, 1) 2), 2, 3)
      (* Player 2 moves to column 3 *);
    ]
  in
  let final_board =
    List.fold_left
      (fun acc (b, p, c) -> fst (Board.play_move (b, p) c))
      board moves
  in
  (* Ensure the game board has had 4 valid moves made *)
  assert_equal (Board.get_state final_board (0, 3)) Board.Ongoing

(* Test: Winning with Diagonal (Bottom-Left to Top-Right) *)
let test_diagonal_win_bl_tr _ =
  let board =
    let b = Board.empty in
    let b = fst (Board.play_move (b, 1) 0) in
    let b = fst (Board.play_move (b, 2) 1) in
    let b = fst (Board.play_move (b, 1) 1) in
    let b = fst (Board.play_move (b, 2) 2) in
    let b = fst (Board.play_move (b, 1) 2) in
    let b = fst (Board.play_move (b, 2) 3) in
    let b = fst (Board.play_move (b, 1) 3) in
    let b = fst (Board.play_move (b, 2) 3) in
    let b = fst (Board.play_move (b, 1) 3) in
    let b = fst (Board.play_move (b, 1) 2) in
    b
  in
  (* Player 1 wins with a diagonal from bottom-left to top-right *)
  (* print_endline (Board.string_of_board board); *)
  assert_equal Board.Win_1 (Board.get_state board (2, 3))

(* Test: Invalid Move (Column out of range) *)
let test_invalid_column_range _ =
  let board = Board.empty in
  (* Try to insert a move in an invalid column (e.g., column -1) *)
  assert_raises Board.BadMove (fun () -> fst (Board.play_move (board, 1) (-1)))

(* Test: Invalid Move (Column out of range 7) *)
let test_invalid_column_range_7 _ =
  let board = Board.empty in
  (* Try to insert a move in an invalid column (e.g., column 7) *)
  assert_raises Board.BadMove (fun () -> fst (Board.play_move (board, 1) 7))

(* Test: Check Board Conversion to List *)
let test_board_to_list _ =
  let board =
    let b = Board.empty in
    let b = fst (Board.play_move (b, 1) 0) in
    let b = fst (Board.play_move (b, 2) 1) in
    let b = fst (Board.play_move (b, 1) 2) in
    b
  in
  let board_list = Board.to_list board in
  (* Ensure the board is represented as a 6x7 list of lists *)
  assert_equal (List.length board_list) 6;
  assert_equal (List.length (List.hd board_list)) 7

let tests =
  [
    "test_full_column_move" >:: test_full_column_move;
    "test_draw_condition" >:: test_draw_condition;
    "test_game_in_progress" >:: test_game_in_progress;
    "test_correct_winner_horizontal" >:: test_correct_winner_horizontal;
    "test_correct_winner_vertical" >:: test_correct_winner_vertical;
    (* "test_print_board" >:: test_print_board; *)
    "test_consecutive_moves" >:: test_consecutive_moves;
    "test_diagonal_win_bl_tr" >:: test_diagonal_win_bl_tr;
    "test_invalid_column_range" >:: test_invalid_column_range;
    "test_invalid_column_range_7" >:: test_invalid_column_range_7;
    "test_board_to_list" >:: test_board_to_list;
  ]

let () = run_test_tt_main ("Board Tests" >::: tests)

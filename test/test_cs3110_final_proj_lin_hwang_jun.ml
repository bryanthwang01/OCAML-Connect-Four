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

  let string_of_int_list lst =
    let rec helper = function
      | [] -> ""
      | [ h ] -> string_of_int h
      | h :: t -> string_of_int h ^ "; " ^ helper t
    in
    let body = helper lst in
    "[ " ^ body ^ " ]"
end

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

  let make_illegal_move_test moves_lst last_move =
    let rec helper curr_board_player moves_lst =
      match moves_lst with
      | [] -> curr_board_player
      | h :: t -> helper (Board.play_move curr_board_player h) t
    in
    let board = helper (Board.empty, 1) moves_lst in
    (* print_endline (Board.string_of_board (fst board)); *)
    TestFuncs.test_exception "illegal move test"
      (TestFuncs.string_of_int_list moves_lst)
      (fun (bp, m) -> Board.play_move bp m)
      (board, last_move) Board.BadMove

  let make_full_column_move_tests () =
    let rec lst_of_length length i =
      match length with
      | 0 -> []
      | _ -> i :: lst_of_length (length - 1) i
    in

    let moves_list_list =
      [
        (lst_of_length 6 0, 0);
        ([ 0; 4; 1; 5; 2; 0; 0; 4; 1; 0; 5; 0; 0 ], 0);
        ([ 5; 4; 5; 2; 5; 5; 3; 5; 5; 4; 6 ], 5);
      ]
    in
    let rec helper = function
      | [] -> []
      | (moves_lst, last_move) :: t ->
          make_illegal_move_test moves_lst last_move :: helper t
    in

    helper moves_list_list

  let make_out_of_bounds_move_tests () =
    let moves_list_list =
      [ ([], -1); ([ 6; 2; 5 ], -1); ([], -1000); ([ 0; 4; 6 ], 7) ]
    in
    List.map
      (fun (moves_lst, last_move) -> make_illegal_move_test moves_lst last_move)
      moves_list_list

  let rec make_moves curr_board moves_lst =
    match moves_lst with
    | [] -> curr_board
    | h :: t -> make_moves (Board.play_move curr_board h) t

  let make_vertical_four_tests (moves_list, last_move, who_wins) =
    let board = make_moves (Board.empty, 1) moves_list in
    (* print_endline (Board.string_of_board (fst board)); *)
    TestFuncs.test "vertical four test"
      (TestFuncs.string_of_int_list moves_list)
      (fun (board_n_player, move) ->
        Board.get_state
          (fst (Board.play_move board_n_player move))
          (Board.find_move (fst board_n_player) move))
      (board, last_move)
      (match who_wins with
      | 1 -> Board.Win_1
      | 2 -> Board.Win_2
      | _ -> failwith "Invalid test case")

  let make_horizontal_four_tests (moves_list, last_move, who_wins) =
    let board = make_moves (Board.empty, 1) moves_list in
    (* print_endline (Board.string_of_board (fst board)); *)
    let function_to_test (bp, m) =
      Board.get_state
        (fst (Board.play_move board m))
        (Board.find_move (fst board) m)
    in
    TestFuncs.test "horizontal four test"
      (TestFuncs.string_of_int_list moves_list)
      function_to_test (board, last_move)
      (match who_wins with
      | 1 -> Board.Win_1
      | 2 -> Board.Win_2
      | _ -> failwith "Invalid test case")

  let make_front_diagonal_four_tests (moves_list, last_move, who_wins) =
    let board = make_moves (Board.empty, 1) moves_list in
    (* print_endline (Board.string_of_board (fst board)); *)
    let function_to_test (bp, m) =
      Board.get_state
        (fst (Board.play_move board m))
        (Board.find_move (fst board) m)
    in
    TestFuncs.test "front diagonal four test"
      (TestFuncs.string_of_int_list moves_list)
      function_to_test (board, last_move)
      (match who_wins with
      | 1 -> Board.Win_1
      | 2 -> Board.Win_2
      | _ -> failwith "Invalid test case")

  let make_backs_diagonal_four_tests (moves_list, last_move, who_wins) =
    let board = make_moves (Board.empty, 1) moves_list in
    (* print_endline (Board.string_of_board (fst board)); *)
    TestFuncs.test "back diagonal test"
      (TestFuncs.string_of_int_list moves_list)
      (fun (bp, m) ->
        Board.get_state
          (fst (Board.play_move board m))
          (Board.find_move (fst board) m))
      (board, last_move)
      (match who_wins with
      | 1 -> Board.Win_1
      | 2 -> Board.Win_2
      | _ -> failwith "Invalid test case")

  let make_four_connected_tests () =
    let vertical_tests =
      [
        ([ 1; 2; 3; 4; 2; 3; 4; 4; 3; 2 ], 4, 1);
        ([ 6; 1; 2; 3; 4; 2; 3; 4; 4; 3; 2 ], 4, 2);
        (* ([ 1; 2; 3; 4; 2; 3; 4; 4; 3; 4 ], 2, 1); *)
      ]
    in
    let horizontal_tests =
      [
        ([ 0; 0; 1; 1; 2; 2; 5; 3; 5 ], 3, 2);
        ([ 0; 1; 2; 3; 4; 1; 1; 2; 2; 3; 4 ], 0, 2);
        ([ 6; 0; 0; 1; 1; 2; 2; 5; 3; 5 ], 3, 1);
        ([ 6; 0; 1; 2; 3; 4; 1; 1; 2; 2; 3; 4 ], 0, 1);
      ]
    in
    let front_diagonal =
      [
        ([ 1; 2; 3; 4; 2; 3; 4; 4; 3; 2 ], 4, 1);
        ([ 4; 3; 2; 4; 3; 4; 1; 0; 2; 0; 3; 6 ], 4, 1);
      ]
    in
    let backs_diagonal =
      [
        ([ 5; 4; 3; 2; 4; 3; 2; 2; 3; 4 ], 2, 1);
        ([ 2; 3; 4; 2; 3; 2; 5; 6; 4; 6; 3; 0 ], 2, 1);
      ]
    in
    List.flatten
      [
        List.map (fun case -> make_vertical_four_tests case) vertical_tests;
        List.map (fun case -> make_horizontal_four_tests case) horizontal_tests;
        List.map
          (fun case -> make_front_diagonal_four_tests case)
          front_diagonal;
        List.map
          (fun case -> make_backs_diagonal_four_tests case)
          backs_diagonal;
      ]
    

  let tests =
    List.flatten
      [
        make_is_done_tests "test_data/is_done.csv";
        make_find_move_tests "test_data/find_move.csv";
        make_find_move_raises_tests "test_data/find_move_raises.csv";
        make_full_column_move_tests ();
        make_out_of_bounds_move_tests ();
        make_four_connected_tests ();
      ]
end

(*===============================================================*)

module ETester = struct
  (* Test: Full Column Move (Invalid Move) *)
  let test_full_column_move _ =
    let board =
      let b = Board.empty in
      let b = fst (Board.play_move (b, 1) 0) in
      let b = fst (Board.play_move (b, 2) 0) in
      let b = fst (Board.play_move (b, 1) 0) in
      let b = fst (Board.play_move (b, 2) 0) in
      let b = fst (Board.play_move (b, 1) 0) in
      let b = fst (Board.play_move (b, 2) 0) in
      b
    in
    (* Try to insert a move into the full column 0 — should raise BadMove *)
    assert_raises Board.BadMove (fun () -> fst (Board.play_move (board, 1) 0))

  (* Test: Draw Condition (Board is Full, No Winner) *)
  let test_draw_condition _ =
    let draw_board =
      let rec helper curr_board_player moves_lst =
        match moves_lst with
        | [] -> curr_board_player
        | h :: t -> helper (Board.play_move curr_board_player h) t
      in
      let moves_lst =
        let rec helper i =
          if i < 18 then (i / 6) :: helper (i + 1)
          else if i < 35 then ((i / 6) + 1) :: helper (i + 1)
          else if i < 41 then 3 :: helper (i + 1)
          else [ 6 ]
        in
        helper 0
      in
      helper (Board.empty, 1) moves_lst |> fst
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
    (* print_endline board_str; *)
    (* Ensure the string representation of the board is valid, just check that
       it's non-empty. *)
    assert_bool "Board string should not be empty" (board_str <> "")

  (* Test: Multiple Consecutive Moves *)
  let test_consecutive_moves _ =
    let board = Board.empty in
    let moves =
      [
        (board, 1, 0);
        (fst (Board.play_move (board, 1) 0), 2, 1);
        (fst (Board.play_move (board, 2) 1), 1, 2);
        (fst (Board.play_move (board, 1) 2), 2, 3);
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
    assert_raises Board.BadMove (fun () ->
        fst (Board.play_move (board, 1) (-1)))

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
end

(*===============================================================*)

module AiTester = struct
  let make_max_valuation_index_test test_arr expected =
    TestFuncs.test "AiTester" "max_valuation_index" Ai.max_valuation_index
      test_arr expected

  let make_max_valuation_index_tests () =
    let test_cases =
      [
        ([| 1; 5; 3; 7; 6; 5; 3 |], (3, 7));
        ([| 0; 0; 0; 0; 0; 0; 0 |], (3, 0));
        ([| 0; 1; 0; 0; 2; 0; 0 |], (4, 2));
        ([| 0; 0; 1; 0; 0; 1; 0 |], (2, 1));
      ]
    in
    let rec make_max_valuation_index_tests_list cases =
      match cases with
      | [] -> []
      | h :: t -> (
          match h with
          | case_arr, case_expected ->
              make_max_valuation_index_test case_arr case_expected
              :: make_max_valuation_index_tests_list t)
    in
    make_max_valuation_index_tests_list test_cases

  let make_max_valuation_index_length_test test_array =
    TestFuncs.test_exception "AiTester"
      "max_valuation_index_length must have input array of length 7"
      Ai.max_valuation_index test_array Ai.InvalidValuationArray

  let make_max_valuation_index_length_tests () =
    let test_cases =
      [
        [| 1; 5; 3; 7; 6; 5 |];
        [| 4; 5; 1000; -400; 3; 6; 1; 2; 3; 4 |];
        [| 0 |];
      ]
    in
    let rec make_max_valuation_index_length_tests_list cases =
      match cases with
      | [] -> []
      | case_arr :: other_cases ->
          make_max_valuation_index_length_test case_arr
          :: make_max_valuation_index_length_tests_list other_cases
    in
    make_max_valuation_index_length_tests_list test_cases

  let make_string_of_int_array_test test_arr expected =
    TestFuncs.test "AiTester" "string_of_int_array" Ai.string_of_int_array
      test_arr expected

  let make_string_of_int_array_tests () =
    let test_cases =
      [
        ([| 1; 5; 3; 7; 6; 5; 3 |], "1 5 3 7 6 5 3");
        ([| 0; 1; 0; 0; 2; 0; 0 |], "0 1 0 0 2 0 0");
        ([| 0; 0; 1; 0; 0; 1; 0 |], "0 0 1 0 0 1 0");
      ]
    in
    List.map
      (fun test_case ->
        match test_case with
        | case_arr, case_expected ->
            make_string_of_int_array_test case_arr case_expected)
      test_cases

  let make_string_of_int_array_length_test test_array =
    TestFuncs.test_exception "AiTester"
      "string_of_int_array must have input array of length 7"
      Ai.string_of_int_array test_array Ai.InvalidValuationArray

  let make_string_of_int_array_length_tests () =
    let test_cases =
      [
        [| 1; 5; 3; 7; 6; 5 |];
        [| 4; 5; 1000; -400; 3; 6; 1; 2; 3; 4 |];
        [| 0 |];
      ]
    in
    List.map
      (fun test_array -> make_string_of_int_array_length_test test_array)
      test_cases

  let make_minimax_equals_alpha_beta_test (board, turn) =
    (* print_endline (string_of_int (fst (Ai.minimax_alpha_beta (board, turn)))
       ^ string_of_int (snd (Ai.minimax_alpha_beta (board, turn))));
       print_endline (string_of_int (fst (Ai.minimax (board, turn))) ^
       string_of_int (snd (Ai.minimax (board, turn)))); *)
    "AiTester=>minimax and alpha beta pruning return the same value"
    >:: fun _ ->
    assert_equal
      (Ai.minimax (board, turn))
      (Ai.minimax_alpha_beta (board, turn))

  let make_minimax_equals_alpha_beta_tests () =
    let test_cases =
      [
        (* [ 3; 3; 4; 2; 3; 3; 4; 3; 5; 6; 4; 4; 5; 5; 6; 3; 2; 4; 5; 4; 5; 1;
           1; 1; 1; ]; *)
        [ 3; 3; 3; 3; 5; 2; 4; 6; 4; 3; 4; 4; 2; 3; 2; 2; 1; 2; 5 ];
        (* [ 3; 0; 0; 3; 4 ]; *)
      ]
    in
    List.map
      (fun moves ->
        let empty_board_turn = (Board.empty, 1) in
        let board_turn =
          List.fold_left
            (fun acc a -> Board.play_move acc a)
            empty_board_turn moves
        in
        (* board_turn |> fst |> Board.string_of_board |> print_endline; *)
        make_minimax_equals_alpha_beta_test board_turn)
      test_cases

  let make_minimax_choice_test (board, turn) bad_move =
    print_endline (string_of_int (fst (Ai.minimax_alpha_beta (board, turn))));
    "AiTester=>minimax doesn't make *obviously* bad short term choices"
    >:: fun _ -> assert (fst (Ai.minimax_alpha_beta (board, turn)) <> bad_move)

  let make_minimax_choice_tests () =
    let test_cases =
      [
        ([ 3; 0; 0; 3; 4 ], 3);
        ([ 1; 1; 2; 2; 3; 3 ], 6);
        ([ 1; 0; 2; 2; 3 ], 3);
        ([ 0; 0; 1; 2; 6; 1; 1; 2 ], 3);
        ([3; 3; 3; 4; 4; 4], 4);
        ([0; 0; 1; 2; 2; 3; 1; 1], 1);
        ([3; 0; 4; 1; 2; 6; 5; 2; 4; 3; 2; 1; 6; 5; 0; 4], 5);

      ]
    in
    List.map
      (fun (moves, bad_move) ->
        let empty_board_turn = (Board.empty, 1) in
        let board_turn =
          List.fold_left
            (fun acc a -> Board.play_move acc a)
            empty_board_turn moves
        in
        (* board_turn |> fst |> Board.string_of_board |> print_endline; *)
        make_minimax_choice_test board_turn bad_move)
      test_cases

  
      let make_hint_test (board, turn) expected_move =
        Printf.printf "Testing hint for turn: %d\n" turn;
        Printf.printf "Current board state:\n%s\n" (Board.string_of_board board);
        Printf.printf "Expected move: %s\n"
          (match expected_move with Some col -> string_of_int col | None -> "None");
        "" >:: fun _ ->
        assert (Ai.hint board turn = expected_move)

  let make_hint_tests () =
    let test_cases = [
      (* Test Case 1: Avoid Vertical Loss *)
      ([1; 0; 1; 0; 1; 0], 0); 

      (* Test Case 2: Avoid Horizontal Loss *)
      ([0; 6; 1; 5; 2; 4], 3); 

      (* Test Case 3: Winning Move *)
      ([0; 1; 0; 1; 0; 1; 0], 0); 

      (* Test Case 4: Avoid neighboring column *)
      ([3; 3; 2; 2; 3; 3; 2; 2; 3], 6); 

      (* Test Case 5: Avoid Diagonal Loss *)
      ([1; 2; 2; 1; 3; 3; 4; 4; 5; 5; 5; 4],5); 

      (* Test Case 6: Empty Board *)
      ([],6); 

      (* Test Case 7: Almost Full Board *)
      ([0; 0; 1; 1; 2; 2; 3; 3; 4; 4; 5; 5; 6; 6], 6);

      (* Test Case 8: All Columns Full Except One *)
      ([0; 0; 0; 0; 0; 0; 1; 1; 1; 1; 1; 1; 2; 2; 2; 2; 2; 2; 3], 4);

      (* Test Case 9: Multiple Safe Moves *)
      ([0; 1; 0; 1; 2; 1; 3; 4], 1);

      (* Test Case 10: Multiple Winning Moves *)
      ([0; 1; 0; 1; 2; 2; 3; 3], 6);

      (* Test Case 11: No Safe Move *)
      ([3; 3; 4; 4; 5; 5; 6; 6; 3; 3; 4; 4; 5; 5], 5);


    ] in

    List.map (fun (moves, expected_move) ->
      let empty_board_turn = (Board.empty, 1) in
      let board_turn =
        List.fold_left
          (fun acc move -> Board.play_move acc move)
          empty_board_turn
          moves
      in
      make_hint_test (fst board_turn, snd board_turn) (Some expected_move)
    ) test_cases
  let tests =
    List.flatten
      [
        make_max_valuation_index_tests ();
        make_max_valuation_index_length_tests ();
        make_string_of_int_array_tests ();
        make_string_of_int_array_length_tests ();
        make_minimax_equals_alpha_beta_tests ();
        make_minimax_choice_tests ();
        make_hint_tests ();
      ]
end

let () =
  run_test_tt_main
    ("TEST SUITE"
    >::: List.flatten [ BoardTester.tests; ETester.tests; AiTester.tests ])

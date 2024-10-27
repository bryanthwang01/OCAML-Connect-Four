open OUnit2
open Cs3110_final_proj_lin_hwang_jun.Board.Connect4Board

let sample_board : t =
  [
    [ ' '; ' '; ' '; ' '; ' '; ' '; ' ' ];
    [ ' '; ' '; ' '; ' '; ' '; ' '; ' ' ];
    [ ' '; ' '; 'X'; ' '; ' '; ' '; ' ' ];
    [ ' '; 'O'; 'X'; ' '; ' '; ' '; ' ' ];
    [ 'O'; 'X'; 'O'; ' '; ' '; ' '; ' ' ];
    [ 'X'; 'O'; 'X'; 'O'; ' '; ' '; ' ' ];
  ]

let test_string_of_board _ =
  let expected_output =
    "  |   |   |   |   |   |  \n---------------------------\n"
    ^ "  |   |   |   |   |   |  \n---------------------------\n"
    ^ "  |   | X |   |   |   |  \n---------------------------\n"
    ^ "  | O | X |   |   |   |  \n---------------------------\n"
    ^ "O | X | O |   |   |   |  \n---------------------------\n"
    ^ "X | O | X | O |   |   |  "
  in
  let output = string_of_board sample_board in
  print_endline "Expected:";
  print_endline expected_output;
  print_endline "Actual:";
  print_endline output;
  assert_equal expected_output output

(* yuh *)
let test_play_move _ =
  let expected_board =
    [
      [ ' '; ' '; ' '; ' '; ' '; ' '; ' ' ];
      [ ' '; ' '; ' '; ' '; ' '; ' '; ' ' ];
      [ ' '; 'X'; 'X'; ' '; ' '; ' '; ' ' ];
      [ ' '; 'O'; 'X'; ' '; ' '; ' '; ' ' ];
      [ 'O'; 'X'; 'O'; ' '; ' '; ' '; ' ' ];
      [ 'X'; 'O'; 'X'; 'O'; ' '; ' '; ' ' ];
    ]
  in
  let board, next_turn = play_move (sample_board, 1) 2 in
  print_endline "testing play_move_stack";
  print_endline "Expected board:";
  print_endline (string_of_board expected_board);
  print_endline "Actual board:";
  print_endline (string_of_board board);
  assert_equal (string_of_board expected_board) (string_of_board board);
  assert_equal 2 next_turn

let test_play_move_invalid_column_low _ =
  print_endline "Expected: BadMove exception";
  assert_raises BadMove (fun () -> play_move (sample_board, 1) 0)

let test_play_move_invalid_column_high _ =
  print_endline "Expected: BadMove exception";
  assert_raises BadMove (fun () -> play_move (sample_board, 1) 8)
(* yuh *)

let suite =
  "test suite for Connect4Board"
  >::: [
         "test_string_of_board" >:: test_string_of_board;
         "test_play_move" >:: test_play_move;
         "test_play_move_invalid_column_low"
         >:: test_play_move_invalid_column_low;
         "test_play_move_invalid_column_high"
         >:: test_play_move_invalid_column_high;
       ]

let () = run_test_tt_main suite

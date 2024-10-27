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

let suite =
  "test suite for Connect4Board"
  >::: [ "test_string_of_board" >:: test_string_of_board ]

let () = run_test_tt_main suite

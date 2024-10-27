open OUnit2
open Cs3110_final_proj_lin_hwang_jun.Board
open Csv

module TestFuncs = struct
  module B = Connect4Board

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
          (tot @ [ (parse_meta_data a, B.board_of_csv part) ], [])
        else (tot, part @ [ a ]))
      ([], []) (Csv.load path)
end

(*===============================================================*)
(*===============================================================*)

module MakeBoardTester (B : Board with type t = Connect4Board.t) = struct
  type t = Connect4Board.t

  let make_is_done_tests path =
    let meta_data_of_csv lst =
      try
        ( List.nth lst 0,
          (int_of_string (List.nth lst 1), int_of_string (List.nth lst 2)),
          match List.nth lst 3 with
          | "1" -> B.Win_1
          | "2" -> B.Win_2
          | "Ongoing" -> B.Ongoing
          | "Draw" -> B.Draw
          | _ -> failwith "Improper Meta Data" )
      with _ -> failwith "Improper Meta Data"
    in
    let boards, _ = TestFuncs.csv_parse meta_data_of_csv path in
    let string_of_state state =
      match state with
      | B.Win_1 -> "Win_1"
      | B.Win_2 -> "Win_2"
      | B.Ongoing -> "Ongoing"
      | B.Draw -> "Draw"
    in
    List.map
      (fun ((title, (row, col), state), board) ->
        TestFuncs.test "IS_DONE" title
          (fun board -> B.is_done board (row, col))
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
          (fun board -> B.find_move board move)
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
          (fun (b, m) -> B.find_move b m)
          (board, move) B.BadMove)
      boards

  let tests =
    List.flatten
      [
        make_is_done_tests "test_data/is_done.csv";
        make_find_move_tests "test_data/find_move.csv";
        make_find_move_raises_tests "test_data/find_move_raises.csv";
      ]
end

(* let sample_board : Connect4Board.t =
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
  assert_raises BadMove (fun () -> play_move (sample_board, 1) 8) *)
(* yuh *)

module BoardTester = MakeBoardTester (Connect4Board)

let suite = "TEST SUITE" >::: List.flatten [ BoardTester.tests ]
let () = run_test_tt_main suite

open Cs3110_final_proj_lin_hwang_jun
open Graphics

type t = Board.t
type state = Board.state

let width, height, message_height = (700, 600, 35)
let cell_width, cell_height = (width / 7, height / 6)
let my_blue, my_red, my_yellow = (0x2234C0, 0xE03030, 0xF0F010)
let my_dark_red, my_dark_yellow = (0xB03000, 0xD0D060)

let display_board board coor =
  (* clear_graph (); *)
  set_color my_blue;
  fill_rect 0 0 width height;
  let board_list = Board.to_list board in
  for row = 0 to 5 do
    for col = 0 to 6 do
      let x = col * cell_width in
      let y = (5 - row) * cell_height in
      let piece = List.nth (List.nth board_list row) col in
      (if (row, col) = coor then set_color black
       else
         match piece with
         | 'X' -> set_color my_dark_red
         | 'O' -> set_color my_dark_yellow
         | _ -> set_color white);
      (* let rad = cell_width / (if (x, y) = coor then 4 else 3) in *)
      fill_circle (x + (cell_width / 2)) (y + (cell_height / 2)) (cell_width / 3);
      (match piece with
      | 'X' -> set_color my_red
      | 'O' -> set_color my_yellow
      | _ -> set_color white);
      (* let rad = cell_width / (if (x, y) = coor then 4 else 3) in *)
      fill_circle (x + (cell_width / 2)) (y + (cell_height / 2)) (cell_width / 4)
    done
  done

let display_message ?state message =
  (* let text_width, text_height = text_size message in *)
  set_color
    (match state with
    | Some x -> (
        match x with
        | Board.Win_1 -> my_red
        | Board.Win_2 -> my_yellow
        | Board.Draw -> white
        | _ -> my_blue)
    | None -> my_blue);
  fill_rect 0 height width message_height;
  set_text_size 100;
  set_color
    (match state with
    | Some x -> (
        match x with
        | Board.Win_1 -> white
        | Board.Win_2 -> black
        | Board.Draw -> black
        | _ -> white)
    | None -> white);
  moveto 20 (height + 10);
  draw_string message

let message_of_state state =
  match state with
  | Board.Win_1 -> "Player 1 wins!"
  | Board.Win_2 -> "Player 2 wins!"
  | Board.Draw -> "The game is a draw!"
  | Board.Ongoing -> ""

let rec get_input ?message (board, turn) =
  display_message
    ((match message with
     | Some string -> string ^ ": "
     | None -> "")
    ^ "Player " ^ string_of_int turn ^ " to move");

  let status = wait_next_event [ Button_down ] in
  try
    let move = status.mouse_x / cell_width in
    let _ = Board.find_move board move in
    move
  with x ->
    get_input (board, turn)
      ~message:
        ("Invalid input. Please enter a"
        ^
        match x with
        | Failure _ -> "n integer"
        | Board.BadMove -> " (non-filled) column's number"
        | _ -> " legal move")

let rec loop (board, turn) is_pvp =
  let move =
    if (not is_pvp) && turn = 2 then Ai.which_move board
    else get_input (board, turn)
  in
  (* print_endline (string_of_int move); *)
  let new_board, new_turn =
    try Board.play_move (board, turn) move with Board.BadMove -> (board, turn)
  in
  (* print_endline (Board.string_of_board new_board); *)
  display_board new_board (Board.find_move board move);
  match Board.get_state new_board (Board.find_move board move) with
  | Board.Ongoing -> loop (new_board, new_turn) is_pvp
  | x ->
      display_message (message_of_state x) ~state:x;
      ignore (read_key ())

let play is_pvp =
  open_graph (Printf.sprintf " %dx%d" width (height + message_height));
  set_window_title "Connect 4";
  display_board Board.empty (-1, -1);
  try
    let _ = loop (Board.empty, 1) is_pvp in
    ()
  with _ -> print_endline "Game Closed"

let () = play false

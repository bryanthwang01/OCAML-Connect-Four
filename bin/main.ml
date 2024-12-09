open Cs3110_final_proj_lin_hwang_jun
open Graphics

type t = Board.t
type state = Board.state

let message_of_state state =
  match state with
  | Board.Win_1 -> "Player 1 wins!"
  | Board.Win_2 -> "Player 2 wins!"
  | Board.Draw -> "The game is a draw!"
  | Board.Ongoing -> ""

(* let board_width, board_height, message_height = (700, 600, 35) let
   cell_dimensions.width, cell_dimensions.height = (board_width / 7,
   board_height / 6) *)
let my_blue, my_red, my_yellow = (0x2234C0, 0xE03030, 0xF0F010)

type colors = {
  board_background : color;
  player_one : color;
  player_two : color;
  recent_piece_highlight : color;
  player_one_highlight : color;
  player_two_highlight : color;
}

let colors =
  {
    board_background = my_blue;
    player_one = my_red;
    player_two = my_yellow;
    recent_piece_highlight = black;
    player_one_highlight = 0xB03000;
    player_two_highlight = 0xD0D060;
  }

type dimensions = {
  width : int;
  height : int;
}

let board_dimensions = { width = 700; height = 600 }
let message_dimensions = { width = 700; height = 35 }

let cell_dimensions =
  { width = board_dimensions.width / 7; height = board_dimensions.height / 6 }

(* let my_dark_red, my_dark_yellow = (0xB03000, 0xD0D060) *)

let display_board board coor =
  (* clear_graph (); *)
  let bg_color = colors.board_background in
  set_color bg_color;
  fill_rect 0 0 board_dimensions.width board_dimensions.height;
  let board_list = Board.to_list board in
  let get_piece board row_index col_index =
    let rec get_nth lst i =
      match lst with
      | [] -> failwith "Index out of Bounds."
      | h :: t -> if i = 0 then h else get_nth t (i - 1)
    in
    get_nth (get_nth board row_index) col_index
  in
  let highlight_piece () = set_color black in
  for row = 0 to 5 do
    for col = 0 to 6 do
      let gui_x_coor = col * cell_dimensions.width in
      let gui_y_coor = (5 - row) * cell_dimensions.height in
      let piece = get_piece board_list row col in
      (if (row, col) = coor then highlight_piece ()
       else
         match piece with
         | 'X' -> set_color colors.player_one_highlight
         | 'O' -> set_color colors.player_two_highlight
         | _ -> set_color white);
      (* let rad = cell_dimensions.width / (if (x, y) = coor then 4 else 3)
         in *)
      fill_circle
        (gui_x_coor + (cell_dimensions.width / 2))
        (gui_y_coor + (cell_dimensions.height / 2))
        (cell_dimensions.width / 3);
      (match piece with
      | 'X' -> set_color colors.player_one
      | 'O' -> set_color colors.player_two
      | _ -> set_color white);
      (* let rad = cell_dimensions.width / (if (x, y) = coor then 4 else 3)
         in *)
      fill_circle
        (gui_x_coor + (cell_dimensions.width / 2))
        (gui_y_coor + (cell_dimensions.height / 2))
        (cell_dimensions.width / 4)
    done
  done

let display_message ?state message =
  (* let text_width, text_height = text_size message in *)
  let message_color =
    match state with
    | Some x -> (
        match x with
        | Board.Win_1 -> colors.player_one
        | Board.Win_2 -> colors.player_two
        | Board.Draw -> white
        | _ -> colors.board_background)
    | None -> colors.board_background
  in
  set_color message_color;
  fill_rect 0 board_dimensions.height message_dimensions.width
    message_dimensions.height;
  set_text_size 100;
  let text_color =
    match state with
    | Some x -> (
        match x with
        | Board.Win_1 -> white
        | Board.Win_2 -> black
        | Board.Draw -> black
        | _ -> white)
    | None -> white
  in
  set_color text_color;
  moveto 20 (board_dimensions.height + 10);
  draw_string message

let rec get_move_input ?message (board, turn) =
  display_message
    ((match message with
     | Some string -> string ^ ": "
     | None -> "")
    ^ "Player " ^ string_of_int turn ^ " to move");

  let status = wait_next_event [ Button_down ] in
  try
    let move = status.mouse_x / cell_dimensions.width in
    let _ = Board.find_move board move in
    move
  with x ->
    get_move_input (board, turn)
      ~message:
        ("Invalid input. Please "
        ^
        match x with
        | Failure _ -> "click on a valid column"
        | Board.BadMove -> "click on a (non-filled) column"
        | _ -> "make a legal move")

let button_width = 200
let button_height = 50
let window_width = 700
let window_height = 600
let title_colors = [ 0xFF5733; 0xFF8D1A; 0xFFC300; 0xDAF7A6; 0x33FF57 ]
let button_background = 0x282828
let button_text_color = 0xFFFFFF
let background_color = 0x121212

let draw_ascii_title () =
  let title =
    [
      "                                    __     __ __    ";
      "  _________  ____  ____  ___  _____/ /_   / // /   ";
      " / ___/ __ \\/ __ \\/ __ \\/ _ \\/ ___/ __/  / // /_   ";
      "/ /__/ /_/ / / / / / / /  __/ /__/ /_   /__  __/   ";
      "\\___/\\____/_/ /_/_/ /_/\\___/\\___/\\__/     /_/      ";
    ]
  in
  let start_x = 200 in
  let start_y = 500 in
  let y = ref start_y in
  List.iteri
    (fun i line ->
      set_color (List.nth title_colors (i mod List.length title_colors));
      moveto start_x !y;
      draw_string line;
      y := !y - 12)
    title

let draw_button x y label =
  set_color button_background;
  fill_rect x y button_width button_height;
  set_color button_text_color;
  moveto (x + 20) (y + 15);
  draw_string label

let welcome_screen () =
  open_graph (Printf.sprintf " %dx%d" window_width window_height);
  set_window_title "Connect 4";
  set_color background_color;
  fill_rect 0 0 window_width window_height;
  draw_ascii_title ();
  draw_button 250 300 "Player vs Player";
  draw_button 250 200 "Player vs AI";

  let rec wait_for_choice () =
    let status = wait_next_event [ Button_down ] in
    if
      status.mouse_x >= 250
      && status.mouse_x <= 250 + button_width
      && status.mouse_y >= 300
      && status.mouse_y <= 300 + button_height
    then (
      close_graph ();
      true)
    else if
      status.mouse_x >= 250
      && status.mouse_x <= 250 + button_width
      && status.mouse_y >= 200
      && status.mouse_y <= 200 + button_height
    then (
      close_graph ();
      false)
    else wait_for_choice ()
  in
  wait_for_choice ()

let rec loop (board, turn) is_pvp =
  let move =
    if (not is_pvp) && turn = 2 then Ai.which_move board
    else get_move_input (board, turn)
  in
  let new_board, new_turn =
    try Board.play_move (board, turn) move with Board.BadMove -> (board, turn)
  in
  display_board new_board (Board.find_move board move);
  match Board.get_state new_board (Board.find_move board move) with
  | Board.Ongoing -> loop (new_board, new_turn) is_pvp
  | x ->
      display_message (message_of_state x) ~state:x;
      ignore (read_key ())

let play is_pvp =
  open_graph
    (Printf.sprintf " %dx%d" board_dimensions.width
       (board_dimensions.height + message_dimensions.height));
  set_window_title "Connect 4";
  display_board Board.empty (-1, -1);
  try
    let _ = loop (Board.empty, 1) is_pvp in
    ()
  with _ -> print_endline "Game Closed"

let () =
  let is_pvp = welcome_screen () in
  play is_pvp

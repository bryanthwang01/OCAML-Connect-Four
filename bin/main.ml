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
let sidebar_width = 200

let cell_dimensions =
  { width = board_dimensions.width / 7; height = board_dimensions.height / 6 }

let display_board board coor =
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
      fill_circle
        (gui_x_coor + (cell_dimensions.width / 2))
        (gui_y_coor + (cell_dimensions.height / 2))
        (cell_dimensions.width / 3);
      (match piece with
      | 'X' -> set_color colors.player_one
      | 'O' -> set_color colors.player_two
      | _ -> set_color white);
      fill_circle
        (gui_x_coor + (cell_dimensions.width / 2))
        (gui_y_coor + (cell_dimensions.height / 2))
        (cell_dimensions.width / 4)
    done
  done

let draw_sidebar () =
  set_color black;
  fill_rect board_dimensions.width 0 sidebar_width board_dimensions.height

let draw_sidebar_buttons () =
  let button_width = 150 in
  let button_height = 50 in
  let draw_button x y label =
    set_color 0x282828;
    fill_rect x y button_width button_height;
    set_color white;
    moveto (x + 20) (y + 15);
    draw_string label
  in
  draw_button (board_dimensions.width + 20) 500 "Hint";
  draw_button (board_dimensions.width + 20) 400 "Exit";
  ()

let play_sound () = Graphics.sound 440 100

let display_message ?state message =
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

let celebration_p1 =
  [
    "  ___        _  __      ___         _ ";
    " | _ \\___ __| | \\ \\    / (_)_ _  __| |";
    " |   / -_) _` |  \\ \\/\\/ /| | ' \\(_-<_|";
    " |_|_\\___\\__,_|   \\_/\\_/ |_|_||_/__(_)";
    "                                       ";
  ]

let celebration_p2 =
  [
    "  __   __   _ _                     _         _ ";
    "  \\ \\ / /__| | |_____ __ __ __ __ _(_)_ _  __| |";
    "   \\ V / -_) | / _ \\ V  V / \\ V  V / | ' \\(_-<_|";
    "    |_|\\___|_|_\\___/\\_/\\_/   \\_/\\_/|_|_||_/__(_)";
    "                                                ";
  ]

(* Define colors for victory screens *)
let win_color_1 = 0xB22222 (* Light Red for Player 1 *)
let win_color_2 = 0xD4AF37 (* Light Green for Player 2 *)

let draw_large_text text x y scale =
  (* Draw each character in the text with scaling *)
  String.iteri
    (fun i char ->
      let offset_x = x + (i * scale * 8) in
      (* Adjust horizontal spacing *)
      let offset_y = y in
      for dx = 0 to scale - 1 do
        for dy = 0 to scale - 1 do
          moveto (offset_x + dx) (offset_y + dy);
          draw_char char
        done
      done)
    text

let celebrate_winner state =
  let display_ascii ascii_art =
    let x = 250 in
    let start_y = 350 in
    let y = ref start_y in
    List.iter
      (fun line ->
        moveto x !y;
        draw_string line;
        y := !y - 12)
      ascii_art
  in

  (* Set the background color based on the winner *)
  let bg_color =
    match state with
    | Board.Win_1 -> win_color_1
    | Board.Win_2 -> win_color_2
    | _ -> white
  in

  (* Clear only the board area with the selected background color *)
  set_color bg_color;
  fill_rect 0 0 board_dimensions.width
    (board_dimensions.height + message_dimensions.height);

  let text =
    match state with
    | Board.Win_1 -> "PLAYER 1 WINS!"
    | Board.Win_2 -> "PLAYER 2 WINS!"
    | _ -> "GAME OVER!"
  in
  set_color black;
  draw_large_text text 200 450 3;
  (* Scale = 3 for larger text *)
  (* Display victory ASCII art *)
  let ascii_art =
    match state with
    | Board.Win_1 -> celebration_p1
    | Board.Win_2 -> celebration_p2
    | _ -> [ "Game Over!" ]
  in
  set_color black;
  display_ascii ascii_art;

  (* Draw the sidebar again to ensure it remains visible *)
  draw_sidebar ();
  draw_sidebar_buttons ();

  (* Wait for user interaction, allowing sidebar buttons to work *)
  let rec wait_for_exit () =
    let status = wait_next_event [ Button_down ] in
    if
      status.mouse_x >= board_dimensions.width + 20
      && status.mouse_x <= board_dimensions.width + 170
    then
      if status.mouse_y >= 400 && status.mouse_y <= 450 then
        exit 0 (* Exit button *)
      else if status.mouse_y >= 500 && status.mouse_y <= 550 then
        (* Hint button does nothing post-game, leaving empty just in case we
           need it *)
        wait_for_exit ()
      else wait_for_exit ()
    else wait_for_exit ()
  in
  wait_for_exit ()

let rec get_move_input ?message (board, turn) =
  display_message
    ((match message with
     | Some string -> string ^ ": "
     | None -> "")
    ^ "Player " ^ string_of_int turn ^ " to move");

  let status = wait_next_event [ Button_down ] in
  play_sound ();
  if
    status.mouse_x >= board_dimensions.width + 20
    && status.mouse_x <= board_dimensions.width + 170
    && status.mouse_y >= 400 && status.mouse_y <= 450
  then exit 0
  else if
    status.mouse_x >= board_dimensions.width + 20
    && status.mouse_x <= board_dimensions.width + 170
    && status.mouse_y >= 500 && status.mouse_y <= 550
  then
    match Ai.hint board turn with
    | Some col ->
        let hint_message = "Hint: Try column " ^ string_of_int (col + 1) in
        get_move_input (board, turn) ~message:hint_message
    | None -> get_move_input (board, turn) ~message:"No Winning"
  else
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

let rec loop (board, turn) is_pvp =
  let move =
    if (not is_pvp) && turn = 2 then Ai.which_move board
    else get_move_input (board, turn)
  in
  let new_board, new_turn =
    try Board.play_move (board, turn) move with Board.BadMove -> (board, turn)
  in
  display_board new_board (Board.find_move board move);
  draw_sidebar ();
  draw_sidebar_buttons ();
  match Board.get_state new_board (Board.find_move board move) with
  | Board.Ongoing -> loop (new_board, new_turn) is_pvp
  | x -> if celebrate_winner x then exit 0

let welcome_screen () =
  open_graph
    (Printf.sprintf " %dx%d" board_dimensions.width
       (board_dimensions.height + message_dimensions.height));
  set_window_title "Connect 4";
  set_color 0x121212;
  fill_rect 0 0 board_dimensions.width
    (board_dimensions.height + message_dimensions.height);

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
  let title_colors = [ 0xFF5733; 0xFF8D1A; 0xFFC300; 0xDAF7A6; 0x33FF57 ] in
  List.iteri
    (fun i line ->
      set_color (List.nth title_colors (i mod List.length title_colors));
      moveto start_x !y;
      draw_string line;
      y := !y - 12)
    title;

  let button_width = 200 in
  let button_height = 50 in
  let draw_button x y label =
    set_color 0x282828;
    fill_rect x y button_width button_height;
    set_color white;
    moveto (x + 20) (y + 15);
    draw_string label
  in
  draw_button 250 300 "Player vs Player";
  draw_button 250 200 "Player vs AI";

  let rec wait_for_choice () =
    let status = wait_next_event [ Button_down ] in
    if
      status.mouse_x >= 250 && status.mouse_x <= 450 && status.mouse_y >= 300
      && status.mouse_y <= 350
    then (
      close_graph ();
      true)
    else if
      status.mouse_x >= 250 && status.mouse_x <= 450 && status.mouse_y >= 200
      && status.mouse_y <= 250
    then (
      close_graph ();
      false)
    else wait_for_choice ()
  in
  wait_for_choice ()

let play is_pvp =
  open_graph
    (Printf.sprintf " %dx%d"
       (board_dimensions.width + sidebar_width)
       (board_dimensions.height + message_dimensions.height));
  set_window_title "Connect 4";
  set_color 0x121212;
  fill_rect 0 0
    (board_dimensions.width + sidebar_width)
    (board_dimensions.height + message_dimensions.height);
  display_board Board.empty (-1, -1);
  draw_sidebar ();
  draw_sidebar_buttons ();
  try
    let _ = loop (Board.empty, 1) is_pvp in
    ()
  with _ -> print_endline "Game Closed"

let () =
  let is_pvp = welcome_screen () in
  play is_pvp

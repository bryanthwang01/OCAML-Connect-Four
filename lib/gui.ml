open Graphics
open Board
open User_interface

module MakeMyGUI (B : Board) : UI with type t = B.t with type state = B.state =
struct
  type t = B.t
  type state = B.state

  let width, height, message_height = (700, 600, 35)
  let cell_width, cell_height = (width / 7, height / 6)
  let my_blue, my_red, my_yellow = (0x2234C0, 0xD00010, 0xF0F010)

  let display_board board =
    (* clear_graph (); *)
    set_color my_blue;
    fill_rect 0 0 width height;
    let board_list = B.to_list board in
    for row = 0 to 5 do
      for col = 0 to 6 do
        let x = col * cell_width in
        let y = (5 - row) * cell_height in
        let piece = List.nth (List.nth board_list row) col in
        (match piece with
        | 'X' -> set_color my_red
        | 'O' -> set_color my_yellow
        | _ -> set_color white);
        fill_circle
          (x + (cell_width / 2))
          (y + (cell_height / 2))
          (min cell_width cell_height / 3)
      done
    done

  let display_message ?state message =
    (* let text_width, text_height = text_size message in *)
    set_color
      (match state with
      | Some x -> (
          match x with
          | B.Win_1 -> my_red
          | B.Win_2 -> my_yellow
          | B.Draw -> white
          | _ -> my_blue)
      | None -> my_blue);
    fill_rect 0 height width message_height;
    set_text_size 100;
    set_color
      (match state with
      | Some x -> (
          match x with
          | B.Win_1 -> white
          | B.Win_2 -> black
          | B.Draw -> black
          | _ -> white)
      | None -> white);
    moveto 20 (height + 10);
    draw_string message

  let message_of_state state =
    match state with
    | B.Win_1 -> "Player 1 wins!"
    | B.Win_2 -> "Player 2 wins!"
    | B.Draw -> "The game is a draw!"
    | B.Ongoing -> ""

  let rec get_input ?message (board, turn) =
    display_message
      ((match message with
       | Some string -> string ^ ": "
       | None -> "")
      ^ "Player " ^ string_of_int turn ^ " to move");

    let status = wait_next_event [ Button_down ] in
    try
      let move = (status.mouse_x / cell_width) + 1 in
      let _ = B.find_move board move in
      move
    with x ->
      get_input (board, turn)
        ~message:
          ("Invalid input. Please enter a"
          ^
          match x with
          | Failure _ -> "n integer"
          | B.BadMove -> " (non-filled) column's number"
          | _ -> " legal move")

  let rec loop (board, turn) =
    display_board board;
    let move = get_input (board, turn) in
    let new_board, new_turn =
      try B.play_move (board, turn) move with B.BadMove -> (board, turn)
    in
    match B.get_state new_board (B.find_move board move) with
    | B.Ongoing -> loop (new_board, new_turn)
    | x ->
        display_board new_board;
        display_message (message_of_state x) ~state:x;
        ignore (read_key ())

  let play () =
    open_graph (Printf.sprintf " %dx%d" width (height + message_height));
    set_window_title "Connect 4";
    loop (B.empty, 1)
end

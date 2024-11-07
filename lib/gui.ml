open Graphics
open Board

module GUI (B : Board) = struct
  let width = 700
  let height = 600
  let cell_width = width / 7
  let cell_height = height / 6
  let board = ref B.empty
  let turn = ref 1

  let delay seconds =
    let start_time = Sys.time () in
    while Sys.time () < start_time +. seconds do
      ()
    done

  let draw_board () =
    clear_graph ();
    set_color blue;
    fill_rect 0 0 width height;
    let board_list = B.to_list !board in
    for row = 0 to 5 do
      for col = 0 to 6 do
        let x = col * cell_width in
        let y = (5 - row) * cell_height in
        set_color white;
        fill_circle
          (x + (cell_width / 2))
          (y + (cell_height / 2))
          (min cell_width cell_height / 3);
        let piece = List.nth (List.nth board_list row) col in
        match piece with
        | 'X' ->
            set_color red;
            fill_circle
              (x + (cell_width / 2))
              (y + (cell_height / 2))
              (min cell_width cell_height / 3)
        | 'O' ->
            set_color yellow;
            fill_circle
              (x + (cell_width / 2))
              (y + (cell_height / 2))
              (min cell_width cell_height / 3)
        | _ -> ()
      done
    done

  let handle_move col =
    try
      let row, _ = B.find_move !board (col + 1) in
      let new_board, new_turn = B.play_move (!board, !turn) (col + 1) in
      board := new_board;
      turn := new_turn;
      draw_board ();
      match B.is_done !board (row, col) with
      | B.Win_1 ->
          set_text_size 36;
          (* Increase text size *)
          let text = "Player 1 (X) wins!" in
          let text_width = text_size text |> fst in
          let x = (width / 2) - (text_width / 2) in
          let y = height / 2 in
          set_color white;
          fill_rect (x - 10) (y - 10) (text_width + 20) 50;
          (* Draw background rectangle *)
          set_color red;
          moveto x y;
          draw_string text;
          delay 3.0;
          (* Delay to give the player time to see the message *)
          ignore (read_key ())
      | B.Win_2 ->
          set_text_size 36;
          (* Increase text size *)
          let text = "Player 2 (O) wins!" in
          let text_width = text_size text |> fst in
          let x = (width / 2) - (text_width / 2) in
          let y = height / 2 in
          set_color white;
          fill_rect (x - 10) (y - 10) (text_width + 20) 50;
          (* Draw background rectangle *)
          set_color yellow;
          moveto x y;
          draw_string text;
          delay 3.0;
          (* Delay to give the player time to see the message *)
          ignore (read_key ())
      | B.Draw ->
          set_text_size 36;
          (* Increase text size *)
          let text = "The game is a draw!" in
          let text_width = text_size text |> fst in
          let x = (width / 2) - (text_width / 2) in
          let y = height / 2 in
          set_color white;
          fill_rect (x - 10) (y - 10) (text_width + 20) 50;
          (* Draw background rectangle *)
          set_color black;
          moveto x y;
          draw_string text;
          delay 3.0;
          (* Delay to give the player time to see the message *)
          ignore (read_key ())
      | B.Ongoing -> ()
    with B.BadMove -> ()

  let rec game_loop () =
    let status = wait_next_event [ Button_down ] in
    let col = status.mouse_x / cell_width in
    handle_move col;
    game_loop ()

  let start () =
    open_graph (Printf.sprintf " %dx%d" width height);
    set_window_title "Connect 4";
    draw_board ();
    game_loop ()
end

module MyUI = GUI (Connect4Board)

let () = MyUI.start ()

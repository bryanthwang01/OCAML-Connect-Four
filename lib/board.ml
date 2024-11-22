open Csv

  type t = char list list

  exception BadMove

  let empty = List.init 6 (fun _ -> List.init 7 (fun _ -> ' '))

  let board_of_csv data =
    assert (List.length data = 6);
    List.map
      (fun x ->
        assert (List.length x = 7);
        List.map
          (fun field ->
            match field with
            | "X" -> 'X'
            | "O" -> 'O'
            | "-" -> ' '
            | _ -> failwith "Invalid character in CSV")
          x)
      data

  let string_of_board (board : t) : string =
    let row_to_string =
      List.fold_left (fun acc a -> acc ^ String.make 1 a ^ " | ") "| "
    in
    let rows = List.map row_to_string board in
    let sep = String.make ((List.length (List.hd board) * 4) + 1) '-' in
    sep ^ "\n" ^ String.concat ("\n" ^ sep ^ "\n") rows ^ "\n" ^ sep

  let find_move board col =
    if col < 1 || col > 7 then raise BadMove;
    let col_index = col - 1 in
    let rec find_coor row =
      if row < 0 then raise BadMove;
      if List.nth (List.nth board row) col_index = ' ' then (row, col_index)
      else find_coor (row - 1)
    in
    find_coor (List.length board - 1)

  let play_move (board, turn) move =
    let row, col = find_move board move in
    let char = if turn = 1 then 'X' else 'O' in
    let new_board =
      List.mapi
        (fun i -> List.mapi (fun j t -> if i = row && j = col then char else t))
        board
    in
    let next_turn = (turn mod 2) + 1 in
    (new_board, next_turn)

  type state =
    | Win_1
    | Win_2
    | Draw
    | Ongoing

  let get_state board (row, col) =
    let check_line line =
      let str_line = List.map (String.make 1) line |> String.concat "" in
      if String.length str_line < 4 then Ongoing
      else
        let rec check_substring i =
          if i > String.length str_line - 4 then Ongoing
          else if String.sub str_line i 4 = "XXXX" then Win_1
          else if String.sub str_line i 4 = "OOOO" then Win_2
          else check_substring (i + 1)
        in
        check_substring 0
    in

    let check_horizontal () =
      (* Check horizontal win *)
      let line = List.nth board row in
      check_line line
    in

    let check_vertical () =
      (* Check vertical win *)
      let line = List.map (fun row -> List.nth row col) board in
      check_line line
    in

    let out r c =
      r < 0
      || r >= List.length board
      || c < 0
      || c >= List.length (List.hd board)
    in

    let check_diagonal_down () =
      (* Check diagonal win (down-right) *)
      let line =
        let rec aux r c acc =
          if out r c then acc
          else aux (r + 1) (c + 1) (List.nth (List.nth board r) c :: acc)
        in
        aux (row - min row col) (col - min row col) []
      in
      if List.length line < 4 then Ongoing else check_line line
    in

    let check_diagonal_up () =
      (* Check diagonal win (up-right) *)
      let line =
        let rec aux r c acc =
          if out r c then acc
          else aux (r - 1) (c + 1) (List.nth (List.nth board r) c :: acc)
        in
        aux
          (row + min (List.length board - row - 1) col)
          (col - min (List.length board - row - 1) col)
          []
        |> List.rev
      in
      if List.length line < 4 then Ongoing else check_line line
    in

    let check_draw () =
      not (List.fold_left (fun acc a -> acc || a = ' ') false (List.hd board))
    in

    (* Check all directions *)
    if check_horizontal () <> Ongoing then check_horizontal ()
    else if check_vertical () <> Ongoing then check_vertical ()
    else if check_diagonal_down () <> Ongoing then check_diagonal_down ()
    else if check_diagonal_up () <> Ongoing then check_diagonal_up ()
    else if check_draw () then Draw
    else Ongoing

  let to_list (board : t) : char list list = board
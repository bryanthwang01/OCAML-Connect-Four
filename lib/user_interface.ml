open Board

module type UI = sig
  type t
  type state

  val print_board : t * int -> unit
  val loop : t * int -> unit
  val play : unit
  val get_input : ?message:string -> t * int -> int
  val print_message : state -> unit
end

module MakeMyUI (B : Board) : UI with type t = B.t with type state = B.state =
struct
  type t = B.t
  type state = B.state

  let rec ( *^ ) string i = if i = 0 then "" else string ^ (string *^ (i - 1))

  let print_board (board, turn) =
    print_endline (B.string_of_board board);
    print_endline "  1   2   3   4   5   6   7  "

  let print_message s =
    match s with
    | B.Win_1 -> print_endline "Player 1 (X) wins!"
    | B.Win_2 -> print_endline "Player 2 (O) wins!"
    | B.Draw -> print_endline "The game is a draw!"
    | B.Ongoing -> ()

  let rec get_input ?message (board, turn) =
    print_endline
      (match message with
      | Some string -> ("\027[A\027[K" *^ 2) ^ string
      | None -> "");
    Printf.printf "\n\027[APlayer %d's turn. Enter column (1-7): " turn;
    try
      let move = read_int () in
      let _, _ = B.find_move board move in
      move
    with x ->
      get_input (board, turn)
        ~message:
          ("\027[31mInvalid input. Please enter a"
          ^ (match x with
            | Failure _ -> "n integer"
            | B.BadMove -> " (non-filled) column's number"
            | _ -> " legal move")
          ^ "\027[0m")

  let rec loop (board, turn) =
    print_board (board, turn);
    let move = get_input (board, turn) in

    let new_board, new_turn =
      try B.play_move (board, turn) move with B.BadMove -> (board, turn)
    in
    print_string ("\027[A\027[K" *^ 16);
    match B.is_done new_board (B.find_move board move) with
    | B.Ongoing -> loop (new_board, new_turn)
    | x ->
        print_board (new_board, new_turn);
        print_message x;
        print_endline ""

  let play =
    print_endline "";
    loop (B.empty, 1)
end

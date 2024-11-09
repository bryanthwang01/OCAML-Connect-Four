open Board

module type UI = sig
  type t
  type state

  val display_board : t -> unit
  val loop : t * int -> unit
  val play : unit -> unit
  val get_input : ?message:string -> t * int -> int
  val message_of_state : state -> string
  val display_message : ?state:state -> string -> unit
end

module MakeMyUI (B : Board) : UI with type t = B.t with type state = B.state =
struct
  type t = B.t
  type state = B.state

  let rec ( *^ ) string i = if i = 0 then "" else string ^ (string *^ (i - 1))

  let display_board board =
    print_endline (B.string_of_board board);
    print_endline "  1   2   3   4   5   6   7  "

  let message_of_state s =
    match s with
    | B.Win_1 -> "Player 1 (X) wins!"
    | B.Win_2 -> "Player 2 (O) wins!"
    | B.Draw -> "The game is a draw!"
    | B.Ongoing -> ""

  let display_message ?state = print_endline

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
    display_board board;
    let move = get_input (board, turn) in

    let new_board, new_turn =
      try B.play_move (board, turn) move with B.BadMove -> (board, turn)
    in
    print_string ("\027[A\027[K" *^ 16);
    match B.get_state new_board (B.find_move board move) with
    | B.Ongoing -> loop (new_board, new_turn)
    | x ->
        display_board new_board;
        display_message (message_of_state x);
        print_endline ""

  let play () =
    print_endline "";
    loop (B.empty, 1)
end

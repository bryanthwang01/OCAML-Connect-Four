open Board

module type UI = sig
  type t
  type state

  val print_board : t -> unit
  val loop : t * int -> unit
  val get_input : int -> int
  val print_message : state -> unit
end

module MyUI (B : Board) : UI with type t = B.t with type state = B.state =
struct
  type t = B.t
  type state = B.state

  let print_board board = print_endline (B.string_of_board board)

  let print_message s =
    match s with
    | B.Win_1 -> print_endline "Player 1 (X) wins!"
    | B.Win_2 -> print_endline "Player 2 (O) wins!"
    | B.Draw -> print_endline "The game is a draw!"
    | B.Ongoing -> ()

  let rec get_input turn =
    Printf.printf "Player %d's turn. Enter column (1-7): " turn;
    try
      let move = read_int () in
      move
    with Failure _ ->
      print_endline "Invalid input. Please enter a number.";
      get_input turn

  let rec loop (board, turn) =
    let move = get_input turn in
    try loop (B.play_move (board, turn) move) with B.BadMove -> loop((board, turn))
end

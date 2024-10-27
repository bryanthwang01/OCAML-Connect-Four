module type Board = sig
  type t
  (** [t] is the type of a Connect 4 Board *)

  exception BadMove
  (** Raised when an operation cannot be performed because a move is not a
      number 1 through 7 or if the column to be played in is full. *)

  val string_of_board : t -> string
  (** [string_of_board board] is a string that represents the board's
      configuration. *)

  val play_move : t * int -> int -> t * int
  (** [play_move (board, turn) move] is a pair [(new_board, new_turn)] where
      [new_board] is a new board where a piece has been placed in column [move],
      and [new_turn] is either [1] or [2] designating which player's turn is
      next. Raises [BadMove] on illegal moves. Requires [move] to be legal in
      [board] *)

  type state =
    | Win_1
    | Win_2
    | Draw
    | Ongoing  (** [state] is an enumeration of game states *)

  val is_done : t -> state
  (** [is_done board] is the game's state. *)
end

module Connect4Board = struct
  type t = char list list

  exception BadMove

  let string_of_board (board : t) : string =
    let row_to_string row =
      List.map (String.make 1) row |> String.concat " | "
    in
    let rows = List.map row_to_string board in
    let separator = String.make ((List.length (List.hd board) * 4) - 1) '-' in
    String.concat ("\n" ^ separator ^ "\n") rows

  let play_move (board, turn) move =
    let col = move - 1 in
    if col < 0 || col >= List.length (List.hd board) then raise BadMove;
    let place_piece_in_row row =
      List.mapi
        (fun i cell -> if i = col then if turn = 1 then 'X' else 'O' else cell)
        row
    in
    let rec find_empty_row index =
      if index < 0 then raise BadMove (* Column is full *)
      else if List.nth (List.nth board index) col = ' ' then index
      else find_empty_row (index - 1)
    in
    let row_index = find_empty_row (List.length board - 1) in
    let new_row = place_piece_in_row (List.nth board row_index) in
    let new_board =
      List.mapi (fun i row -> if i = row_index then new_row else row) board
    in

    let next_turn = if turn = 1 then 2 else 1 in
    (new_board, next_turn)

  type state =
    | Win_1
    | Win_2
    | Draw
    | Ongoing

  let is_done board = failwith "TODO"
end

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

  let play_move board move = failwith "TODO"

  type state =
    | Win_1
    | Win_2
    | Draw
    | Ongoing

  let is_done board = failwith "TODO"
end

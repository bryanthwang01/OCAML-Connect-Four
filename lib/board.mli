type t
(** [t] is the type of a Connect 4 Board *)

exception BadMove
(** Raised when an operation cannot be performed because a move is not a
    number 1 through 7 or if the column to be played in is full. *)

val empty : t
(** [empty] is an empty board. *)

val board_of_csv : Csv.t -> t
(** [board_of_csv data] is a board made from the csv data given *)

val string_of_board : t -> string
(** [string_of_board board] is a string that represents the board's
    configuration. *)

val find_move : t -> int -> int * int
(** [find_move board col] is the pair [(row, col)] where a piece could be
    placed *)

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

val get_state : t -> int * int -> state
(** [get_state board (row, col)] is the game's state with [(row, col)] being the
    location of the last move *)

val to_list : t -> char list list
(** [to_list board] returns the board as a list of lists of characters. *)

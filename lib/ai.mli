exception InvalidValuationArray

val which_move : Board.t -> int
(** [which_move board] is a column number that the AI believes is the best to
    play. IMPORTANT: Assumes that the AI is Player 2. *)

val max_valuation_index : int array -> int * int
(** [max arr] is a pair [(index, value)] where [index] is the index of the
    greatest element, which is [value]. Requires [Array.length arr = 7] *)

val string_of_int_array : int array -> string
(** [string_of_int_array arr] is a string representation of [arr]. *)

val minimax : Board.t * int -> int * int
(** [minimax (board, turn)] is a pair [(move, value)] where [move] is the "best"
    move that the minimax complete search finds with valuation of [value], using
    a hidden, predetermined depth (defined in the module) *)

val minimax_alpha_beta : Board.t * int -> int * int
(** [minimax_alpha_beta (board, turn)] is a pair [(move, value)] where [move] is
    the "best" move that the minimax search with alpha beta pruning finds with
    valuation of [value] *)

val hint : Board.t -> int -> int option
(** [hint board turn] suggests a column number that does not lead to immediate
    loss for the current player [turn], or [None] if no safe move is available. *)

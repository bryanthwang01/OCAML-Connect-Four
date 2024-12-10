exception InvalidValuationArray

val which_move : Board.t -> int
(** [which_move board] is a column number that the AI believes is the best to
    play. IMPORTANT: Assumes that the AI is Player 2. *)

val max_valuation_index : int array -> int * int
(** [max arr] is a pair [(index, value)] where [index] is the index of the
    greatest element, which is [value]. Requires [Array.length arr = 7] *)

val string_of_int_array : int array -> string
(** [string_of_int_array arr] is a string representation of [arr]. *)

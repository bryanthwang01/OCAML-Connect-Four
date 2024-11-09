open Board

module type AI = sig
  type t
  (** [t] is the type of a board *)
  val which_move : t -> int
  (** [which_move board]*)
end

module MakeMyAI (B : Board) : AI with type t = B.t = struct
  type t = B.t

  let which_move board = 0
end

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
  let print_message s = failwith "TODO"
  let get_input turn = failwith "TODO"

  let rec loop (board, turn) =
    let move = get_input turn in
    loop (B.play_move (board, turn) move)
end


  type t
  type state

  val display_board : t -> unit
  val loop : t * int -> unit
  val play : unit -> unit
  val get_input : ?message:string -> t * int -> int
  val message_of_state : state -> string
  val display_message : ?state:state -> string -> unit


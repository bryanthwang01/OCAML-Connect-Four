type t
type state

val play : bool -> unit
(** [play is_pvp] opens a new window in which the game can be played where
    [is_pvp] denotes whether the game is person vs person or person vs AI *)

(* val display_board : t -> unit *)
(* val loop : t * int -> unit *)
(* val get_input : ?message:string -> t * int -> int *)
(* val message_of_state : state -> string *)
(* val display_message : ?state:state -> string -> unit *)

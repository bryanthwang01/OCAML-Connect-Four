open Cs3110_final_proj_lin_hwang_jun.Board
open Cs3110_final_proj_lin_hwang_jun.User_interface

module MyUI : UI with type t = Connect4Board.t with type state = Connect4Board.state = MakeMyUI (Connect4Board)

(* let () = MyUI.print_message Connect4Board.Draw; *)
(** [max arr] is a pair [(index, value)] where [index] is the index of the
    greatest element, which is [value]. Requires [Array.length arr = 7] *)
let max arr =
  let abs x = if x < 0 then -x else x in
  let best = ref (0, arr.(0)) in
  for i = 0 to Array.length arr - 1 do
    if snd !best < arr.(i) then best := (i, arr.(i))
      else if abs (3 - i) < abs (3 - fst !best) && snd !best = arr.(i) then best := (i, arr.(i))
  done;
  !best

let string_of_int_array arr =
  let res = ref "" in
  for i = 0 to Array.length arr - 1 do
    res := !res ^ " " ^ string_of_int arr.(i)
  done;
  !res

let which_move board =
  (* let efficient_board () = () in *)
  let value board = 0 in

  (* [aux (board, turn) depth] is a pair [(move, value)] *)
  let rec aux (board, turn) depth =
    let valuations = Array.make 7 (-1000) in
    for i = 0 to 6 do
      if
        try
          let _ = Board.find_move board i in
          true
        with Board.BadMove -> false
      then (
        let new_board = fst (Board.play_move (board, turn) i) in
        let new_state = Board.get_state new_board (Board.find_move board i) in
        (* print_endline (string_of_bool (new_state = Board.Ongoing)); *)
        (* if new_state <> Board.Ongoing then print_endline (Board.string_of_board board); *)
        valuations.(i) <-
          (if depth = 6 then value board
           else if new_state <> Ongoing then
             match new_state with
             | Board.Draw -> 0
             | Board.Win_1 | Board.Win_2 -> 999
             | Board.Ongoing -> failwith "impossible"
           else snd (aux (new_board, (turn mod 2) + 1) (depth + 1))))
    done;
    (* if depth = 0 then *)
      (* print_endline (string_of_int depth ^ ": " ^ string_of_int_array valuations); *)
    match max valuations with
    | move, value -> (move, -value)
  in

  let move = fst (aux (board, 2) 0) in
  (* print_endline (string_of_int move); *)
  move

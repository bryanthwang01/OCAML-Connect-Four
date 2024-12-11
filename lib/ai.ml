let states_explored = ref 0
let max_depth = 6

exception InvalidValuationArray

let max_valuation_index arr =
  if Array.length arr <> 7 then raise InvalidValuationArray;
  let abs x = if x < 0 then -x else x in
  let best = ref (0, arr.(0)) in
  for i = 0 to Array.length arr - 1 do
    if snd !best < arr.(i) then best := (i, arr.(i))
    else if abs (3 - i) < abs (3 - fst !best) && snd !best = arr.(i) then
      best := (i, arr.(i))
  done;
  !best

let string_of_int_array arr =
  if Array.length arr <> 7 then raise InvalidValuationArray;
  let res = ref "" in
  for i = 0 to Array.length arr - 1 do
    if !res = "" then res := string_of_int arr.(i)
    else res := !res ^ " " ^ string_of_int arr.(i)
  done;
  !res

let value board = 0

let rec minimax_alpha_beta_aux (board, turn) depth alpha beta =
  incr states_explored;
  let valuations = Array.make 7 (-1000) in
  let new_alpha = ref alpha in
  let break = ref false in
  for i = 0 to 6 do
    if !break then ()
    else if
      try
        let _ = Board.find_move board i in
        true
      with Board.BadMove -> false
    then (
      let new_board = fst (Board.play_move (board, turn) i) in
      let new_state = Board.get_state new_board (Board.find_move board i) in
      (* print_endline (string_of_bool (new_state = Board.Ongoing)); *)
      (* if new_state <> Board.Ongoing then print_endline (Board.string_of_board
         board); *)
      valuations.(i) <-
        (if depth = max_depth then value board
         else if new_state <> Ongoing then
           match new_state with
           | Board.Draw -> 0
           | Board.Win_1 | Board.Win_2 -> 999 - depth
           | Board.Ongoing -> failwith "impossible"
         else
           snd
             (minimax_alpha_beta_aux
                (new_board, (turn mod 2) + 1)
                (depth + 1) (-beta) (- !new_alpha)));
      new_alpha :=
        if !new_alpha > valuations.(i) then !new_alpha else valuations.(i));
    if !new_alpha > beta then break := true
  done;
  if depth = -1 then print_endline (string_of_int_array valuations);
  match max_valuation_index valuations with
  | move, value -> (move, -value)

let minimax_alpha_beta (board, turn) =
  states_explored := 0;
  minimax_alpha_beta_aux (board, turn) 0 (-1000) 1000

let rec minimax_aux (board, turn) depth =
  let valuations = Array.make 7 (-1000) in
  (* let new_alpha = ref alpha in *)
  let break = ref false in
  for i = 0 to 6 do
    if !break then ()
    else if
      try
        let _ = Board.find_move board i in
        true
      with Board.BadMove -> false
    then
      let new_board = fst (Board.play_move (board, turn) i) in
      let new_state = Board.get_state new_board (Board.find_move board i) in
      (* print_endline (string_of_bool (new_state = Board.Ongoing)); *)
      (* if new_state <> Board.Ongoing then print_endline (Board.string_of_board
         board); *)
      valuations.(i) <-
        (if depth = max_depth then value board
         else if new_state <> Ongoing then
           match new_state with
           | Board.Draw -> 0
           | Board.Win_1 | Board.Win_2 -> 999 - depth
           | Board.Ongoing -> failwith "impossible"
         else snd (minimax_aux (new_board, (turn mod 2) + 1) (depth + 1)))
  done;
  match max_valuation_index valuations with
  | move, value -> (move, -value)

let minimax (board, turn) =
  states_explored := 0;
  minimax_aux (board, turn) 0

let which_move board =
  let move_and_value_alpha_beta = minimax_alpha_beta (board, 2) in
  print_endline (string_of_int !states_explored);
  fst move_and_value_alpha_beta

  let hint board turn =
    let safe_move = ref None in
    for col = 0 to 6 do
      try
        (* Check if the column is playable *)
        let new_board = fst (Board.play_move (board, turn) col) in
        let opponent_turn = (turn mod 2) + 1 in
  
        (* Evaluate the opponent's possible wins *)
        let opponent_can_win =
          List.exists (fun opp_col ->
            try
              let opponent_board = fst (Board.play_move (new_board, opponent_turn) opp_col) in
              match Board.get_state opponent_board (Board.find_move new_board opp_col) with
              | Board.Win_1 when turn = 2 -> true
              | Board.Win_2 when turn = 1 -> true
              | _ -> false
            with Board.BadMove -> false (* Ignore invalid opponent moves *)
          ) [0; 1; 2; 3; 4; 5; 6]
        in
  
        (* If no opponent win exists, this column is safe *)
        if not opponent_can_win && !safe_move = None then
          safe_move := Some col
      with Board.BadMove -> () (* Ignore invalid columns *)
    done;
  
    !safe_move
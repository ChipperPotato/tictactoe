(* Types for tic-tac-toe *)
type player =
  | X
  | O

type square =
  | Empty
  | Mark of player

type board = square array

(* Function that creates a 9 square board, initially empty *)
let initial_board () = Array.make 9 Empty

(* Switch between players *)
let opponent (p : player) =
  match p with
  | X -> O
  | O -> X
;;

(* An array of records, each representing a winning line *)
let line = [ 0, 1, 2; 3, 4, 5; 6, 7, 8; 0, 3, 6; 1, 4, 7; 2, 5, 8; 0, 4, 8; 2, 4, 6 ]

(* Function that takes in a board and returns a play who Some player if *)
(* they won or None if no one won. *)
let winner (board : board) : player option =
  let check ((a, b, c) : int * int * int) : player option =
    match board.(a), board.(b), board.(c) with
    | Mark p, Mark q, Mark r when p = q && q = r -> Some p
    | _ -> None
  in
  List.find_map check line
;;

(* Check if the square is empty *)
let is_empty (s : square) : bool =
  match s with
  | Empty -> true
  | Mark _ -> false
;;

(* Checks if it is draw *)
let is_draw (board : board) : bool =
  winner board = None && not (Array.exists is_empty board)
;;

(* Returns a list of legal moves *)
let legal_moves (board : board) : int list =
  Array.fold_left
    (fun acc i -> if is_empty board.(i) then i :: acc else acc)
    []
    (Array.init (Array.length board) Fun.id)
  |> List.rev
;;

(* Permits only legal moves *)
let make_move (board : board) (player : player) (index : int) : board option =
  if List.mem index (legal_moves board)
  then (
    let new_board = Array.copy board in
    new_board.(index) <- Mark player;
    Some new_board)
  else None
;;

(* Minimax algorithm *)
let rec minimax (board : board) (turn : player) : int =
  match winner board with
  | Some X -> 1
  | Some O -> -1
  | None ->
    if is_draw board
    then 0
    else (
      let scores : int list =
        List.map
          (fun (move : int) ->
             match make_move board turn move with
             | Some next_board -> minimax next_board (opponent turn)
             | None -> failwith "Invalid move somehow")
          (legal_moves board)
      in
      match turn with
      | X -> List.fold_left max (-1) scores
      | O -> List.fold_left min 1 scores)
;;

(* Finds the best move using minimax *)
let best_move (board : board) (turn : player) : int option =
  match legal_moves board with
  | [] -> None
  | first_move :: remaining_moves ->
    let evaluate (move : int) : int =
      match make_move board turn move with
      | Some next_board -> minimax next_board (opponent turn)
      | None -> failwith "Invalid move somehow"
    in
    let best_move, _ =
      List.fold_left
        (fun (best_move, best_score) (move : int) ->
           let score = evaluate move in
           match turn with
           | X when score > best_score -> move, score
           | O when score < best_score -> move, score
           | _ -> best_move, best_score)
        (first_move, evaluate first_move)
        remaining_moves
    in
    Some best_move
;;

(* Print the board *)
let print_board (board : board) : unit =
  let print_square (s : square) : string =
    match s with
    | Empty -> " "
    | Mark X -> "X"
    | Mark O -> "O"
  in
  for i = 0 to 8 do
    Printf.printf " %s " (print_square board.(i));
    if i mod 3 = 2
    then (
      print_newline ();
      if i <> 8 then print_endline "-----------")
    else Printf.printf "|"
  done
;;

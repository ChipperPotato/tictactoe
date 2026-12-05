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

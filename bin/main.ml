open Tictactoe.Game

(* Check whether the game has ended *)
let game_over (board : board) : bool = winner board <> None || is_draw board

(* Human player's turn *)
let human_turn (board : board) : board =
  print_endline "Your turn! Enter a position (1-9), or 'a' to auto-play the best move:";
  let rec read_move () =
    let input = String.lowercase_ascii (String.trim (read_line ())) in
    if input = "a"
    then (
      match best_move board X with
      | Some move ->
        Printf.printf "Auto-playing position %d\n" (move + 1);
        (match make_move board X move with
         | Some new_board -> new_board
         | None -> failwith "Auto-play made an invalid move")
      | None -> board)
    else (
      match int_of_string_opt input with
      | Some index when index >= 1 && index <= 9 ->
        (match make_move board X (index - 1) with
         | Some new_board -> new_board
         | None ->
           print_endline "That position is occupied. Try again.";
           read_move ())
      | _ ->
        print_endline "Invalid input. Enter a number from 1 to 9, or 'a' for auto-play.";
        read_move ())
  in
  read_move ()
;;

(* Computer player's turn *)
let computer_turn (board : board) : board =
  print_endline "Computer is thinking...";
  match best_move board O with
  | Some move ->
    Printf.printf "Computer plays position %d\n" (move + 1);
    (match make_move board O move with
     | Some new_board -> new_board
     | None -> failwith "Computer made an invalid move")
  | None -> board
;;

(* Main game loop *)
let rec play_game (board : board) (turn : player) : unit =
  print_newline ();
  print_board board;
  print_newline ();
  match winner board with
  | Some X -> print_endline "Congratulations! You win!"
  | Some O -> print_endline "Computer wins!"
  | None when is_draw board -> print_endline "It's a draw!"
  | None ->
    let next_board =
      match turn with
      | X -> human_turn board
      | O -> computer_turn board
    in
    play_game next_board (opponent turn)
;;

let () =
  print_endline "Solved Games: Tic-Tac-Toe is boring";
  print_endline "You (X) vs Computer (O)";
  print_endline "Choose positions using with these indices:";
  print_endline " 1 | 2 | 3 ";
  print_endline "-----------";
  print_endline " 4 | 5 | 6 ";
  print_endline "-----------";
  print_endline " 7 | 8 | 9 ";
  print_endline "Press 'a' at any time to auto-play the best move";
  play_game (initial_board ()) X
;;

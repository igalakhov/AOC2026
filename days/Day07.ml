open Lib.Linear
open LinEqSolver.Result

type input = Q.t String.Map.t [@@deriving sexp_of]
type output1 = Q.t * Q.t [@@deriving sexp_of]
type output2 = Q.t * Q.t [@@deriving sexp_of]

let _x = (Fn.flip ( ^ )) "_x"
let _y = (Fn.flip ( ^ )) "_y"

let parse lines =
  String.split_lines lines
  |> List.concat_map ~f:(fun line ->
    match String.split line ~on:' ' |> List.concat_map ~f:(String.split ~on:',') with
    | [ name; "is"; "at"; x; y ] ->
      [ LinEq.of_ints [ 1, _x name ] (-Int.of_string x)
      ; LinEq.of_ints [ 1, _y name ] (-Int.of_string y)
      ]
    | [ name1; "is"; dx; dy; "from"; name2 ] ->
      [ LinEq.of_ints [ 1, _x name2; -1, _x name1 ] (Int.of_string dx)
      ; LinEq.of_ints [ 1, _y name2; -1, _y name1 ] (Int.of_string dy)
      ]
    | [ name1; "is"; "between"; name2; "and"; name3 ] ->
      [ LinEq.of_ints [ 2, _x name1; -1, _x name2; -1, _x name3 ] 0
      ; LinEq.of_ints [ 2, _y name1; -1, _y name2; -1, _y name3 ] 0
      ]
    | parts -> raise_s [%message "cannot parse" (parts : string list)])
  |> LinEqSolver.solve
  |> function
  | Possible bindings -> bindings
  | Impossible -> failwith "Impossible input"
;;

let solve name bindings = Map.find_exn bindings (_x name), Map.find_exn bindings (_y name)
let part1 bindings = solve "SHOVEL" bindings
let part2 bindings = solve "X" bindings

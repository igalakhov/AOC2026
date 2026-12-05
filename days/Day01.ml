type input = int list
type output1 = int [@@deriving sexp_of]
type output2 = int [@@deriving sexp_of]

let parse lines = String.split_lines lines |> List.map ~f:Int.of_string

let solve nums ~compare =
  Int.Map.of_alist_reduce ~f:( + ) (List.map nums ~f:(fun num -> num, 1))
  |> Map.to_alist
  |> List.sort ~compare:(fun p1 p2 -> compare (snd p1) (snd p2))
  |> List.map ~f:fst
  |> Fn.flip List.take 3
  |> List.fold ~init:1 ~f:( * )
;;

let part1 = solve ~compare:(Fn.flip Int.compare)
let part2 = solve ~compare:Int.compare

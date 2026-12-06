open Lib.Util

type input = Pos2D.Set.t
type output1 = int [@@deriving sexp_of]
type output2 = int [@@deriving sexp_of]

let parse map =
  String.split_lines map
  |> List.map ~f:String.to_list
  |> List.concat_mapi ~f:(fun x ->
    List.filter_mapi ~f:(fun y -> function
      | '#' -> Some (2 * x, 2 * y)
      | _ -> None))
  |> Pos2D.Set.of_list
;;

let solve ~genSquare points =
  List.cartesian_product (Set.to_list points) (Set.to_list points)
  |> List.filter_map ~f:genSquare
  |> List.count ~f:(List.for_all ~f:(Set.mem points))
  |> Fn.flip ( / ) 4
;;

let part1 points =
  solve
    ~genSquare:(fun ((x1, y1), (x2, y2)) ->
      if x1 = x2 || y1 = y2 || abs (x1 - x2) <> abs (y1 - y2)
      then None
      else Some [ x1, y1; x1, y2; x2, y1; x2, y2 ])
    points
;;

let part2 points =
  solve
    ~genSquare:(fun ((x1, y1), (x2, y2)) ->
      if x1 = x2 && y1 = y2
      then None
      else (
        let m1, m2 = (x1 + x2) / 2, (y1 + y2) / 2 in
        let v1, v2 = x1 - m1, y1 - m2 in
        Some [ x1, y1; x2, y2; m1 + v2, m2 - v1; m1 - v2, m2 + v1 ]))
    points
;;

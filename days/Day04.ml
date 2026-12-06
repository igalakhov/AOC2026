type pat =
  | Char of char
  | Wild
[@@deriving sexp_of]

type input = pat list list
type output1 = int [@@deriving sexp_of]
type output2 = int [@@deriving sexp_of]

let parse lines =
  String.split_lines lines
  |> List.map ~f:(fun line ->
    String.to_list line
    |> List.map ~f:(function
      | '?' -> Wild
      | c -> Char c))
;;

let solve pat =
  let check pat len =
    let chunks n l =
      let rec transpose = function
        | [] -> []
        | lsts ->
          List.filter_map lsts ~f:List.hd :: transpose (List.filter_map lsts ~f:List.tl)
      in
      let rec groups = function
        | [] -> []
        | l -> List.take l n :: groups (List.drop l n)
      in
      groups l |> transpose
    in
    chunks len pat
    |> List.map ~f:Set.Poly.of_list
    |> List.for_all ~f:(fun p -> Set.length p <= if Set.mem p Wild then 2 else 1)
  in
  Sequence.range 1 (List.length pat)
  |> Sequence.find ~f:(check pat)
  |> Option.value ~default:(List.length pat)
;;

let part1 pats = List.map ~f:solve pats |> List.fold ~init:0 ~f:( + )
let part2 pats = solve (List.concat pats)

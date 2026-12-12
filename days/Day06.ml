type input = int list Int.Map.t
type output1 = int [@@deriving sexp_of]
type output2 = unit [@@deriving sexp_of]

let parse lines =
  String.split_lines lines
  |> List.concat_map ~f:(fun line ->
    match String.split line ~on:'-' with
    | [ f; ts ] ->
      List.concat_map
        (String.split ts ~on:',' |> List.map ~f:Int.of_string)
        ~f:(fun t ->
          let f = Int.of_string f in
          [ t, f; f, t ])
    | _ -> raise_s [%message "Cannot parse" (line : string)])
  |> Int.Map.of_alist_multi
;;

let part1 grid =
  let rec go removed =
    let left = Set.diff (Map.key_set grid) removed in
    match Set.to_list left with
    | [ center ] -> center
    | _ ->
      go
        (Set.union
           removed
           (Map.map grid ~f:(fun neighbors ->
              List.filter neighbors ~f:(Fn.compose not (Set.mem removed)) |> List.length)
            |> Map.filter ~f:(fun deg -> deg = 2 || deg = 3)
            |> Map.key_set))
  in
  go Int.Set.empty
;;

let part2 _ = ()

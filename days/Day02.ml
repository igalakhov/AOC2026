type input = int list
type output1 = int [@@deriving sexp_of]
type output2 = int [@@deriving sexp_of]

let parse lines =
  String.to_list lines
  |> List.drop_last_exn
  |> List.map ~f:(function
    | 'r' -> 0
    | 'o' -> 1
    | 'y' -> 2
    | 'g' -> 3
    | 'b' -> 4
    | 'v' -> 5
    | c -> raise_s [%message "Unknown char" (c : char)])
;;

let cost nums =
  List.fold nums ~init:(0, 0) ~f:(fun (tot, cur) v ->
    ( (tot
       +
       let diff = v - cur in
       if diff <= 0 then 6 + diff else diff)
    , v ))
  |> fst
;;

let part1 = cost

let part2 nums =
  let rec permutations = function
    | [] -> [ [] ]
    | elem :: rest ->
      permutations rest
      |> List.concat_map ~f:(fun perm ->
        List.init ~f:Fn.id (1 + List.length perm)
        |> List.map ~f:(fun idx -> List.take perm idx @ [ elem ] @ List.drop perm idx))
  in
  permutations (List.init ~f:Fn.id 6)
  |> List.map ~f:(fun perm ->
    List.mapi perm ~f:(fun idx v -> idx, v)
    |> Int.Map.of_alist_exn
    |> (fun perm ->
         List.sort nums ~compare:(fun v0 v1 ->
           Int.compare (Map.find_exn perm v0) (Map.find_exn perm v1)))
    |> cost)
  |> List.reduce_exn ~f:Int.max
;;

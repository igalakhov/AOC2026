type instruction =
  | Append of int
  | Mult of int
  | Div of int
  | Replace of int * int
  | Oct
  | Backspace
[@@deriving sexp_of]

type input = instruction list
type output1 = int [@@deriving sexp_of]
type output2 = int [@@deriving sexp_of]

let parse line =
  let digit = Char.get_digit_exn in
  let parseOne = function
    | [ '['; num; ']' ] -> Append (digit num)
    | [ '['; '*'; num; ']' ] -> Mult (digit num)
    | [ '['; '/'; num; ']' ] -> Div (digit num)
    | [ '['; num1; '-'; '>'; num2; ']' ] -> Replace (digit num1, digit num2)
    | [ '['; 'o'; 'c'; 't'; ']' ] -> Oct
    | [ '['; 'b'; 'k'; 's'; 'p'; ']' ] -> Backspace
    | unknown -> raise_s [%message "Cannot parse" (unknown : char list)]
  in
  String.drop_suffix line 1
  |> String.split ~on:' '
  |> List.map ~f:String.to_list
  |> List.map ~f:parseOne
;;

let apply inst num =
  match inst with
  | Append d -> (num * 10) + d
  | Mult d -> num * d
  | Div d -> num / d
  | Replace (d1, d2) ->
    let rec rewrite = function
      | 0 when d1 = 0 -> d2
      | 0 -> 0
      | n ->
        (if n % 10 = d1 then d2 else n % 10)
        + if n >= 10 then 10 * rewrite (n / 10) else 0
    in
    rewrite num
  | Oct ->
    let rec oct = function
      | 0 -> 0
      | n -> (n % 8) + (10 * oct (n / 8))
    in
    oct num
  | Backspace -> num / 10
;;

let expand insts nums =
  Int.Set.union_list
    (nums
     :: (Set.to_list nums
         |> List.map ~f:(fun num -> List.map ~f:(fun inst -> apply inst num) insts)
         |> List.map ~f:Int.Set.of_list))
;;

let part1 insts =
  Fn.apply_n_times ~n:3 (expand insts) (Int.Set.singleton 0) |> Set.fold ~init:0 ~f:( + )
;;

let part2 insts =
  let rec go nums =
    let nums' = expand insts nums |> Set.filter ~f:(fun num -> num <= 9999) in
    if Set.equal nums' nums then nums else go nums'
  in
  go (Int.Set.singleton 0) |> Set.fold ~init:0 ~f:( + )
;;

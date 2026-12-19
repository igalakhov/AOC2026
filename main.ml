open Days

let () =
  let solutions : (module Lib.Types.Solution) Int.Map.t =
    [ 1, (module Day01 : Lib.Types.Solution)
    ; 2, (module Day02 : Lib.Types.Solution)
    ; 3, (module Day03 : Lib.Types.Solution)
    ; 4, (module Day04 : Lib.Types.Solution)
    ; 5, (module Day05 : Lib.Types.Solution)
    ; 6, (module Day06 : Lib.Types.Solution)
    ; 7, (module Day07 : Lib.Types.Solution)
    ; 8, (module Day08 : Lib.Types.Solution)
    ; 9, (module Day09 : Lib.Types.Solution)
    ]
    |> Int.Map.of_alist_exn
  in
  match Sys.get_argv () with
  | [| _; day |] ->
    (match Map.find solutions (Int.of_string day) with
     | Some (module S) ->
       let input = S.parse (In_channel.input_all In_channel.stdin) in
       printf "Part 1: %s\n" (Sexp.to_string_hum [%sexp (S.part1 input : S.output1)]);
       printf "Part 2: %s\n" (Sexp.to_string_hum [%sexp (S.part2 input : S.output2)])
     | None ->
       eprint_s [%message "Unrecognized day" (day : string)];
       exit 1)
  | args ->
    eprint_s [%message "Unrecognized args" (args : string array)];
    exit 1
;;

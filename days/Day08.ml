type input =
  { seed : char list
  ; start : int
  ; length : int
  }
[@@deriving sexp_of]

type output1 = string [@@deriving sexp_of]
type output2 = string [@@deriving sexp_of]

let parse lines =
  match String.split_lines lines |> List.map ~f:(String.split ~on:' ') with
  | [ [ "Seed:"; seed ]
    ; [ "Password"; "start:"; start ]
    ; [ "Password"; "length:"; length ]
    ] ->
    { seed = String.to_list seed
    ; start = Int.of_string start - 1
    ; length = Int.of_string length
    }
  | _ -> raise_s [%message "Unabled to parse" (lines : string)]
;;

let solve { seed; start; length } =
  let seedlen = List.length seed in
  let stepStart step = seedlen + (step * (step - 1) / 2) in
  let firstStep idx =
    match idx < seedlen with
    | true -> 0
    | false ->
      let rec go l r =
        match r - l > 1 with
        | false -> l
        | true ->
          let m = (r + l) / 2 in
          (match stepStart m > idx with
           | true -> go l m
           | false -> go m r)
      in
      go 0 (seedlen + (2 * Float.to_int (Float.sqrt (Float.of_int idx))))
  in
  let rec findChar idx =
    match List.nth seed idx with
    | Some c -> c
    | None ->
      let step = firstStep idx in
      let l = stepStart step in
      let r' = (2 * step) - 2 in
      let offset = idx - l in
      findChar (r' - offset)
  in
  List.init length ~f:(fun idx -> findChar (start + idx)) |> String.of_list
;;

let part1 = solve
let part2 ({ start; _ } as vals) = solve { vals with start = start + 100000000000000 }

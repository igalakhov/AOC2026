open Lib.Util
open Lib.Util.Direction.T
open Continue_or_stop

module Location = struct
  module T = struct
    type t =
      | Obstruction
      | Damaged
      | Vertical
      | Horizontal
      | F
      | L
      | J
      | T (* 7 *)
    [@@deriving sexp_of, enumerate]
  end

  include T

  let isDamaged = function
    | Damaged -> true
    | Obstruction | Vertical | Horizontal | F | L | J | T -> false
  ;;

  let isObstruction = function
    | Obstruction -> true
    | Damaged | Vertical | Horizontal | F | L | J | T -> false
  ;;

  let openDirs = function
    | Obstruction | Damaged -> []
    | Vertical -> [ Up; Down ]
    | Horizontal -> [ Left; Right ]
    | F -> [ Right; Down ]
    | L -> [ Up; Right ]
    | J -> [ Up; Left ]
    | T -> [ Down; Left ]
  ;;

  let value = function
    | Vertical -> 2
    | Horizontal -> 3
    | F -> 5
    | T -> 7
    | L -> 11
    | J -> 13
    | Obstruction | Damaged -> 0
  ;;
end

open Location.T

type input = Location.t Pos2D.Map.t
type output1 = int [@@deriving sexp_of]
type output2 = int Option.t [@@deriving sexp_of]

let parse lines =
  String.split_lines lines
  |> List.concat_mapi ~f:(fun y row ->
    String.to_list row
    |> List.mapi ~f:(fun x c ->
      ( (y, x)
      , match c with
        | '#' -> Obstruction
        | '.' -> Damaged
        | '|' -> Vertical
        | '-' -> Horizontal
        | 'F' -> F
        | 'L' -> L
        | 'J' -> J
        | '7' -> T
        | _ -> raise_s [%message "Cannot parse" (c : char)] )))
  |> Pos2D.Map.of_alist_exn
;;

let fits loc1 dir =
  let conn loc = Location.openDirs loc |> List.mem ~equal:Direction.equal in
  function
  | Damaged -> true
  | (Obstruction | Vertical | Horizontal | F | L | J | T) as loc2 ->
    Bool.equal (conn loc1 dir) (conn loc2 (Direction.flip dir))
;;

let findOneLocation grid pos =
  Location.all
  |> List.filter ~f:(fun loc ->
    (not (Location.isObstruction loc)) && not (Location.isDamaged loc))
  |> List.filter ~f:(fun loc ->
    Direction.all
    |> List.for_all ~f:(fun dir ->
      Pos2D.move ~pos dir
      |> Map.find grid
      |> Option.value ~default:Obstruction
      |> fun loc2 -> fits loc dir loc2))
;;

let findLocations grid =
  Map.filter grid ~f:Location.isDamaged
  |> Map.mapi ~f:(fun ~key:pos ~data:_ -> findOneLocation grid pos)
;;

let merge = Map.merge_skewed ~combine:(fun ~key:_ _ -> Fn.id)

let forcedLocations =
  Map.filter_map ~f:(function
    | [ cand ] -> Some cand
    | _ -> None)
;;

let cost grid =
  Map.map grid ~f:Location.value
  |> Map.to_alist
  |> List.map ~f:(fun ((y, x), v) -> (1 + y + (1000 * x)) * v)
  |> List.fold ~init:0 ~f:( + )
;;

let rec part1 grid =
  let forcedLocations = findLocations grid |> forcedLocations in
  match Map.is_empty forcedLocations with
  | true -> cost grid
  | false -> part1 (merge grid forcedLocations)
;;

let rec checkLoop grid visited pos =
  match Set.mem visited pos with
  | true -> visited, true
  | false ->
    let visited = Set.add visited pos in
    (match Map.find grid pos with
     | None -> visited, false
     | Some Obstruction -> visited, false
     | Some Damaged -> visited, false
     | Some ((Vertical | Horizontal | F | L | J | T) as loc) ->
       Location.openDirs loc
       |> List.fold ~init:(visited, true) ~f:(fun (visited, closed) dir ->
         let visited, closed' = checkLoop grid visited (Pos2D.move dir ~pos) in
         visited, closed && closed'))
;;

let checkConnected grid =
  Map.fold_until
    grid
    ~init:(Pos2D.Set.empty, false)
    ~f:(fun ~key:pos ~data:loc (visited, foundClosed) ->
      match Set.mem visited pos with
      | true -> Continue (visited, foundClosed)
      | false ->
        (match Location.isDamaged loc || Location.isObstruction loc with
         | true -> Continue (visited, foundClosed)
         | false ->
           (match checkLoop grid visited pos with
            | visited, true ->
              (match foundClosed with
               | true -> Stop false
               | false -> Continue (visited, true))
            | visited, false -> Continue (visited, foundClosed))))
    ~finish:(Fn.const true)
;;

let part2 grid =
  let numObstructions = Map.count grid ~f:Location.isObstruction in
  let checkLoop grid pos =
    match checkLoop grid Pos2D.Set.empty pos with
    | visited, true when Set.length visited + numObstructions = Map.length grid -> false
    | _, isValid -> isValid
  in
  let finished = Map.for_all ~f:(Fn.compose not Location.isDamaged) in
  let rec go grid =
    match finished grid && checkConnected grid with
    | true -> Some (cost grid)
    | false ->
      let locations = findLocations grid in
      let forcedLocations = forcedLocations locations in
      (match Map.is_empty forcedLocations with
       | false ->
         let grid =
           Map.fold_until
             ~init:grid
             ~f:(fun ~key:pos ~data:loc grid ->
               let grid = merge grid (Pos2D.Map.singleton pos loc) in
               match checkLoop grid pos with
               | true -> Stop None
               | false -> Continue grid)
             ~finish:Option.some
             forcedLocations
         in
         (match grid with
          | Some grid -> go grid
          | None -> None)
       | true ->
         (match Map.exists locations ~f:List.is_empty with
          | true -> None
          | false ->
            (match
               locations
               |> Map.to_alist
               |> List.min_elt ~compare:(fun (_, c1) (_, c2) ->
                 compare (List.length c1) (List.length c2))
             with
             | Some (pos, candidates) ->
               List.iter_until
                 candidates
                 ~f:(fun candidate ->
                   let grid = merge grid (Pos2D.Map.singleton pos candidate) in
                   match checkLoop grid pos with
                   | true -> Continue ()
                   | false ->
                     (match go grid with
                      | Some ans -> Stop (Some ans)
                      | None -> Continue ()))
                 ~finish:(Fn.const None)
             | _ -> None)))
  in
  go grid
;;

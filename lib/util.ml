module Direction = struct
  module T = struct
    type t =
      | Up
      | Down
      | Left
      | Right
    [@@deriving sexp_of, enumerate, equal]
  end

  include T

  let flip = function
    | Up -> Down
    | Down -> Up
    | Left -> Right
    | Right -> Left
  ;;

  let delta = function
    | Up -> -1, 0
    | Down -> 1, 0
    | Left -> 0, -1
    | Right -> 0, 1
  ;;
end

module Pos2D = struct
  module T = struct
    type t = int * int [@@deriving compare, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)

  let add (y1, x1) (y2, x2) = y1 + y2, x1 + x2
  let move dir ~pos = add (Direction.delta dir) pos
  let neighbors4 pos = Direction.all |> List.map ~f:(move ~pos)
end

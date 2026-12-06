module Pos2D = struct
  module T = struct
    type t = int * int [@@deriving compare, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)
end

module type Solution = sig
  type input
  type output1 [@@deriving sexp_of]
  type output2 [@@deriving sexp_of]

  val parse : string -> input
  val part1 : input -> output1
  val part2 : input -> output2
end

open Continue_or_stop

module Q = struct
  include Q

  let sexp_of_t t = Sexp.Atom (Q.to_string t)
end

module LinEq = struct
  module Coefs = struct
    type t = Q.t String.Map.t [@@deriving sexp_of]
  end

  type t =
    { coefs : Coefs.t
    ; constant : Q.t
    }
  [@@deriving sexp_of]

  module Kind = struct
    type nonrec t =
      | Trivial
      | Contradiction
      | Pivot of string * t
    [@@deriving sexp_of]
  end

  open Kind

  let of_ints coefs constant =
    { coefs =
        List.map ~f:Tuple2.swap coefs |> String.Map.of_alist_exn |> Map.map ~f:Q.of_int
    ; constant = Q.of_int constant
    }
  ;;

  let classify { coefs; constant } =
    let coefs = Map.filter coefs ~f:(Fn.compose (( <> ) 0) Q.sign) in
    match Map.min_elt coefs with
    | None ->
      (match Q.sign constant with
       | 0 -> Trivial
       | _ -> Contradiction)
    | Some (var, coef) ->
      let adjust = Fn.compose (Q.mul (Q.inv coef)) Q.neg in
      Pivot
        ( var
        , { coefs = Map.map (Map.remove coefs var) ~f:adjust; constant = adjust constant }
        )
  ;;

  let sub var { coefs = varcoefs; constant = varconstant } { coefs; constant } =
    match Map.find coefs var with
    | Some varcoef ->
      { coefs =
          Map.merge_skewed
            (Map.remove coefs var)
            (Map.map varcoefs ~f:(Q.mul varcoef))
            ~combine:(fun ~key:_ coef1 coef2 -> Q.add coef1 coef2)
      ; constant = Q.add (Q.mul varcoef varconstant) constant
      }
    | None -> { coefs; constant }
  ;;

  let eval { coefs; constant } bindings =
    Map.fold_until
      coefs
      ~init:constant
      ~f:(fun ~key:var ~data:coef res ->
        match Map.find bindings var with
        | Some varvalue -> Continue (Q.add res (Q.mul varvalue coef))
        | None -> Stop None)
      ~finish:Option.some
  ;;
end

module LinEqSolver = struct
  module Result = struct
    type t =
      | Impossible
      | Possible of Q.t String.Map.t
    [@@deriving sexp_of]
  end

  open Result
  open LinEq.Kind

  let rec solve = function
    | [] -> Possible String.Map.empty
    | eq :: eqs ->
      (match LinEq.classify eq with
       | Contradiction -> Impossible
       | Trivial -> solve eqs
       | Pivot (var, vareq) ->
         (match solve (List.map ~f:(LinEq.sub var vareq) eqs) with
          | Possible bindings ->
            (match LinEq.eval vareq bindings with
             | Some varvalue -> Possible (Map.add_exn bindings ~key:var ~data:varvalue)
             | None -> Possible bindings)
          | Impossible as res -> res))
  ;;
end

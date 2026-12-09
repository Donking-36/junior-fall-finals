module type PREDICATE = sig
  val accept : int -> bool
end

module type FILTER = sig
  val filter : int list -> int list
  val count : int list -> int
end

module Make (P : PREDICATE) : FILTER = struct
  let rec filter lst =
    match lst with
    | [] -> []
    | x :: xs ->
        if P.accept x then
          x :: filter xs
        else
          filter xs

  let rec count lst =
    match lst with
    | [] -> 0
    | x :: xs ->
        if P.accept x then
          1 + count xs
        else
          count xs
end

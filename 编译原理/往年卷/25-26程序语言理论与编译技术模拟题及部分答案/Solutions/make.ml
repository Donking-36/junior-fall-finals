module type LIMIT_TYPE = sig
  val max_limit : int
end

module type LIMITED_SET = sig
  type t

  val empty : t
  val add : int -> t -> t
  val elements : t -> int list
end

module Make (L : LIMIT_TYPE) : LIMITED_SET = struct
  type t = int list

  let empty = []

  let rec insert x l =
    match l with
    | [] -> [ x ]
    | h :: t -> if x < h then x :: l else h :: insert x t
  ;;

  let add x s =
    if List.mem x s then s else if List.length s >= L.max_limit then s else insert x s
  ;;

  let elements s = s
end

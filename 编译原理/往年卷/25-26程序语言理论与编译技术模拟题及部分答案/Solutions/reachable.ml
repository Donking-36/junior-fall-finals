let reachable_count edges n k =
  let graph = Array.make (n + 1) [] in
  List.iter (fun (u, v) -> graph.(u) <- v :: graph.(u)) edges;
  let visited = Array.make (n + 1) false in
  let rec dfs u =
    visited.(u) <- true;
    List.iter (fun v -> if not visited.(v) then dfs v) graph.(u)
  in
  dfs k;
  Array.fold_left (fun acc is_visited -> if is_visited then acc + 1 else acc) 0 visited
;;

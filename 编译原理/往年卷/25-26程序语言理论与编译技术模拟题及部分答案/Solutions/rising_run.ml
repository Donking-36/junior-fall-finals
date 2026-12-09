let longest_rising_run lst =
  match lst with
  | [] -> 0
  | first :: rest ->
      let rec aux previous current_length max_length remaining =
        match remaining with
        | [] -> max_length
        | x :: xs ->
            if x > previous then
              let new_length = current_length + 1 in
              aux x new_length (max max_length new_length) xs
            else
              aux x 1 max_length xs
      in
      aux first 1 1 rest

let rec separate_by_parity lst =
  match lst with
  | [] -> ([], [])
  | x :: xs ->
      let evens, odds = separate_by_parity xs in
      if x mod 2 = 0 then
        (x :: evens, odds)
      else
        (evens, x :: odds)

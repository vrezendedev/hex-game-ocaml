let contains_duplicates lst =
  match List.sort compare lst with
  | [] -> false
  | h :: t ->
      let rec check prev = function
        | [] -> false
        | ch :: _ when ch = prev -> true
        | ch :: ct -> check ch ct
      in
      check h t

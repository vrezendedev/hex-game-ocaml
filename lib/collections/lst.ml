let append_opt (a : 'a list option) (b : 'a list) =
  match a with Some lst -> lst @ b | None -> b

let are_all_equal = function
  | [] -> false
  | h :: t ->
      let equal v = v = h in
      List.for_all equal t

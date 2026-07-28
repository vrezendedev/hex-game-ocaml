let fold n d f =
  let rec aux i acc = if i >= n then acc else aux (i + 1) (f acc i) in
  aux 0 d

(* Table workloads: building and probing hashtables — resizes and misses give
   this wall a different memory profile from the sorts. *)

let%profile build_table n =
  let tbl = Hashtbl.create 16 in
  for i = 0 to n - 1 do
    Hashtbl.replace tbl i (i * i)
  done;
  Hashtbl.length tbl
;;

let%profile probe_table n =
  let tbl = Hashtbl.create 16 in
  for i = 0 to n - 1 do
    Hashtbl.replace tbl i i
  done;
  let hits = ref 0 in
  for i = 0 to (2 * n) - 1 do
    if Hashtbl.mem tbl i then incr hits
  done;
  !hits
;;

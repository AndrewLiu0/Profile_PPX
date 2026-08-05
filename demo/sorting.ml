(* Sorting workloads: comparison sorts over freshly built lists and arrays,
   so this wall's books lean allocation-heavy next to demo.ml's numeric ones. *)

let%profile sort_ints n =
  List.sort compare (List.init n (fun i -> i * 7919 mod n))
;;

let%profile sort_array n =
  let arr = Array.init n (fun i -> i * 104729 mod n) in
  Array.sort compare arr;
  arr.(0)
;;

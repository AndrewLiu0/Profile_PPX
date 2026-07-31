let%profile rec fib n =
  (* Printf.printf "fib called with n = %d\n" n; *)
  if n < 2 then n else fib (n - 1) + fib (n - 2)
;;

(* Printf.printf "fib %d completed, runtime below \n" (n); *)
(* fib 3 fib 2 = fib 0 + fib 1
   + fib 1
*)

let%profile fib_iter n =
  let rec loop n a b = if n = 0 then a else loop (n - 1) b (a + b) in
  loop n 0 1
;;

(* loop 3 0 1 -> loop 2 1 1 -> loop 1 1 2 -> loop 0 2 3 *)
let%profile slow_sum a b =
  Unix.sleepf 0.01;
  a + b
;;

let%profile fast_sum a b = a + b

let%profile alloc_large n =
  let arr = Array.init n Fun.id in
  arr.(n - 1)
;;

(* A sixth binding so the viewer's case pagination has a second page. *)
let%profile join_words n =
  String.length (String.concat "," (List.init n string_of_int))
;;

let () =
  Runtime.set_default_quota (Runtime.Quota.Num_calls 1);
  Printf.printf "fib 3 = %d\n" (fib 3);
  Printf.printf "fib_iter 3 = %d\n" (fib_iter 3);
  Printf.printf "sum = %d\n" (slow_sum 2 3);
  Printf.printf "fast_sum = %d\n" (fast_sum 2 3);
  Printf.printf "alloc_large = %d\n" (alloc_large 1000000);
  Printf.printf "join_words = %d\n" (join_words 50)
;;

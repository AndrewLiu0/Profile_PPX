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

(* Calls a major collection *)
let%profile alloc_then_collect n =
  let last =
    let arr = Array.init n Fun.id in
    arr.(n - 1)
  in
  Gc.full_major ();
  last
;;

let leaked_log = ref []

let%profile log_event n =
  leaked_log := Array.make 10_000 n :: !leaked_log;
  Gc.full_major ();
  List.length !leaked_log
;;

let () =
  Runtime.set_default_quota (Runtime.Quota.Num_calls 1);
  if false then
    (Printf.printf "fib 3 = %d\n" (fib 3);
    Printf.printf "fib_iter 3 = %d\n" (fib_iter 3);
    Printf.printf "sum = %d\n" (slow_sum 2 3);
    Printf.printf "fast_sum = %d\n" (fast_sum 2 3);
    Printf.printf "alloc_large = %d\n" (alloc_large 5000000);
    )
  else
    Printf.printf "alloc_large = %d\n" (alloc_large 5000000);
    Printf.printf "alloc_then_collect = %d\n" (alloc_then_collect 5000000);
    Printf.printf "log_event 1 -> %d entries\n" (log_event 1);
    Printf.printf "log_event 2 -> %d entries\n" (log_event 2);
    Printf.printf "log_event 3 -> %d entries\n" (log_event 3);
    (* print_string (Runtime.Memprof.Leak_report.to_string (Runtime.Memprof.Leak_report.create ())) *)
;;

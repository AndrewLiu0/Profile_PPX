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

let%profile literally_just_adding a b = a + b

(* The amortization pattern for functions too small to time directly (a bare
   add is ~0.4ns; the harness floor is a few ns of closure dispatch): one
   profiled call runs the add in a 1000-step dependent chain, so the shelf's
   slope is 1000 adds — well above the floor — and the per-add cost is the
   slope divided by 1000. The chain is dependent (each add consumes the
   previous result) so the CPU cannot overlap the adds. The body must be
   PLAIN code: calling a [let%profile]'d function here would measure its
   instrumentation (a fresh closure per call, each memprof-sampled during the
   memory pass) instead of the add. *)
let%profile add_x1000 seed =
  let add a b = a + b in
  let rec go acc i = if i > 1000 then acc else go (add acc i) (i + 1) in
  go seed 1
;;

(* Second length for differencing: per-add cost is (slope_100k - slope_1k) /
   99_000, which cancels any fixed per-call charge the harness smears into
   both slopes. *)
let%profile add_x100000 seed =
  let add a b = a + b in
  let rec go acc i = if i > 100_000 then acc else go (add acc i) (i + 1) in
  go seed 1
;;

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

(* Two record types with distinct shapes, so the per-type report has
   something to separate: 2-word int pairs vs 3-word flat float triples on
   the report's header-free basis (each block costs one header word more at
   the machine level). [vec3]'s floats land in a [Record_float] block — same
   size arithmetic, different representation, which the type table knows. *)
type point =
  { x : int
  ; y : int
  }

type vec3 =
  { dx : float
  ; dy : float
  ; dz : float
  }

let%profile make_points n =
  let points = Array.init n (fun i -> { x = i; y = i * 2 }) in
  Array.fold_left (fun acc p -> acc + p.x + p.y) 0 points
;;

let%profile make_vecs n =
  let vecs =
    Array.init n (fun i -> { dx = float_of_int i; dy = 1.0; dz = 2.0 })
  in
  Array.fold_left (fun acc v -> acc +. v.dx +. v.dy +. v.dz) 0.0 vecs
;;

let leaked_log = ref []

let%profile log_event n =
  leaked_log := Array.make 10_000 n :: !leaked_log;
  Gc.full_major ();
  List.length !leaked_log
;;

let () =
  if false
  then (
    Printf.printf "fib 3 = %d\n" (fib 3);
    Printf.printf "fib_iter 3 = %d\n" (fib_iter 3);
    Printf.printf "sum = %d\n" (slow_sum 2 3);
    Printf.printf "fast_sum = %d\n" (literally_just_adding 2 3);
    Printf.printf "alloc_large = %d\n" (alloc_large 5000000))
  else Printf.printf "alloc_large = %d\n" (alloc_large 5000000);
  Printf.printf "literally_just_adding = %d\n" (literally_just_adding 2 3);
  Printf.printf "add_x1000 = %d\n" (add_x1000 0);
  Printf.printf "add_x100000 = %d\n" (add_x100000 0);
  Printf.printf "make_points = %d\n" (make_points 100_000);
  Printf.printf "make_vecs = %.0f\n" (make_vecs 50_000);
  Printf.printf "alloc_then_collect = %d\n" (alloc_then_collect 5000000);
  Printf.printf "log_event 1 -> %d entries\n" (log_event 1);
  Printf.printf "log_event 2 -> %d entries\n" (log_event 2);
  Printf.printf "log_event 3 -> %d entries\n" (log_event 3);
  Printf.printf
    "join_words 200 -> %d chars\n"
    (String.length (Strings.join_words 200));
  Printf.printf "rev_range 500 -> %d\n" (List.hd (Strings.rev_range 500));
  Printf.printf "explode_implode -> %s\n" (Strings.explode_implode "profile");
  Printf.printf
    "sort_ints 1000 -> hd %d\n"
    (List.hd (Sorting.sort_ints 1000));
  Printf.printf "sort_array 1000 -> %d\n" (Sorting.sort_array 1000);
  Printf.printf "build_table 1000 -> %d\n" (Maps.build_table 1000);
  Printf.printf "probe_table 1000 -> %d hits\n" (Maps.probe_table 1000);
  Printf.printf "fill_buffer 1000 -> %d chars\n" (Buffers.fill_buffer 1000);
  Printf.printf "blit_bytes 4096 -> %c\n" (Buffers.blit_bytes 4096)
;;
(* print_string (Babel_bench_runtime.Memprof.Leak_report.to_string
   (Babel_bench_runtime.Memprof.Leak_report.create ())) *)

open! Core

(* [Type_counts] is keyed by opaque site strings, so tests can feed it
   synthetic sites with no ppx involved. The table is global and never reset
   — that is its contract — so each test uses its own site names and asserts
   through [diff] windows rather than absolute table state, the same way
   [Babel_bench_runtime.bench] consumes it.

   [incr]/[incr_constant] are no-ops unless [set_active true] is currently in
   effect — in production only [Babel_bench_runtime.bench] calls it, but a
   test exercising the counter directly has to open that window itself, the
   same way [bench] does, and close it again so it does not leak into
   whichever test runs next. *)

let%expect_test "diff isolates one window and sorts nothing away" =
  let baseline = Babel_bench_runtime.Type_counts.create () in
  Babel_bench_runtime.Type_counts.set_active true;
  Babel_bench_runtime.Type_counts.incr ~site:"w1/a.ml:1:2";
  Babel_bench_runtime.Type_counts.incr ~site:"w1/a.ml:1:2";
  Babel_bench_runtime.Type_counts.incr ~site:"w1/b.ml:9:4";
  Babel_bench_runtime.Type_counts.set_active false;
  let window =
    Babel_bench_runtime.Type_counts.diff
      ~baseline
      ~current:(Babel_bench_runtime.Type_counts.create ())
  in
  print_string (Babel_bench_runtime.Type_counts.to_string window);
  [%expect
    {|
    record constructions by site:
             2  w1/a.ml:1:2
             1  w1/b.ml:9:4
    |}]
;;

let%expect_test "a site that does not move is dropped from the diff" =
  Babel_bench_runtime.Type_counts.set_active true;
  Babel_bench_runtime.Type_counts.incr ~site:"w2/quiet.ml:3:0";
  let baseline = Babel_bench_runtime.Type_counts.create () in
  Babel_bench_runtime.Type_counts.incr ~site:"w2/busy.ml:7:8";
  Babel_bench_runtime.Type_counts.set_active false;
  let window =
    Babel_bench_runtime.Type_counts.diff
      ~baseline
      ~current:(Babel_bench_runtime.Type_counts.create ())
  in
  print_string (Babel_bench_runtime.Type_counts.to_string window);
  [%expect
    {|
    record constructions by site:
             1  w2/busy.ml:7:8
    |}]
;;

let%expect_test "constant-literal sites carry their tag through diff" =
  let baseline = Babel_bench_runtime.Type_counts.create () in
  Babel_bench_runtime.Type_counts.set_active true;
  Babel_bench_runtime.Type_counts.incr_constant ~site:"w4/factory.ml:2:16";
  Babel_bench_runtime.Type_counts.incr ~site:"w4/dynamic.ml:5:8";
  Babel_bench_runtime.Type_counts.set_active false;
  let window =
    Babel_bench_runtime.Type_counts.diff
      ~baseline
      ~current:(Babel_bench_runtime.Type_counts.create ())
  in
  print_string (Babel_bench_runtime.Type_counts.to_string window);
  [%expect
    {|
    record constructions by site:
             1  w4/factory.ml:2:16  (constant literal)
             1  w4/dynamic.ml:5:8
    |}]
;;

let%expect_test "an empty window renders as none" =
  let baseline = Babel_bench_runtime.Type_counts.create () in
  let window =
    Babel_bench_runtime.Type_counts.diff
      ~baseline
      ~current:(Babel_bench_runtime.Type_counts.create ())
  in
  print_string (Babel_bench_runtime.Type_counts.to_string window);
  [%expect {|
    record constructions by site:
      (none)
    |}]
;;

(* The scope rule this module exists to enforce: [incr] is a genuine no-op
   while inactive — not merely "uncounted in this window", but never touching
   the table at all. A call made entirely outside [set_active true] must be
   invisible to every future window too. *)
let%expect_test "incr does nothing while inactive" =
  let baseline = Babel_bench_runtime.Type_counts.create () in
  Babel_bench_runtime.Type_counts.incr ~site:"w5/outside.ml:1:0";
  Babel_bench_runtime.Type_counts.incr_constant
    ~site:"w5/outside_const.ml:2:0";
  let window =
    Babel_bench_runtime.Type_counts.diff
      ~baseline
      ~current:(Babel_bench_runtime.Type_counts.create ())
  in
  print_string (Babel_bench_runtime.Type_counts.to_string window);
  [%expect {|
    record constructions by site:
      (none)
    |}]
;;

(* The property the whole module is built around: a steady-state [incr]
   allocates nothing, because it runs on the allocation fast path while a
   Memprof tracker is sampling at rate 1.0 — any words here would be sampled
   and attributed to the profiled function. Only a site's first-ever bump may
   allocate (its counter cell, a possible resize), so the site is touched
   once before measuring. [Core.Gc.minor_words] reads the counter through a
   [@@noalloc] stub returning [int], so the measurement itself cannot disturb
   the delta. Measured active, since that is the state the hot path actually
   runs in; the inactive path is a single unboxed bool read and allocates
   nothing by inspection. *)
let%expect_test "steady-state incr allocates zero words" =
  let site = "w3/hot.ml:5:6" in
  Babel_bench_runtime.Type_counts.set_active true;
  Babel_bench_runtime.Type_counts.incr ~site;
  let before = Gc.minor_words () in
  for _ = 1 to 10_000 do
    Babel_bench_runtime.Type_counts.incr ~site
  done;
  let words = Gc.minor_words () - before in
  Babel_bench_runtime.Type_counts.set_active false;
  printf "%d words across 10_000 incrs\n" words;
  [%expect {| 0 words across 10_000 incrs |}]
;;

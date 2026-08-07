(* Tunable knobs for the sampling harness. *)

(* Size the samples array is pre-allocated to, so no allocation happens on
   the hot path. Must comfortably exceed the number of samples a quota's
   worth of batches can produce. *)
let max_samples = 1_000

(* How long [Time_benchmark.time_analysis] keeps taking samples, in
   seconds. This is measured thunk time only: the per-bracket
   bookkeeping (including the full collection that makes "outstanding"
   mean reachable) runs outside the clock, so wall time per binding
   comes out somewhat higher. *)
let quota_secs = 5.0

(* Batch sizes grow by this factor between samples, with a floor of one extra
   call per sample (same as core_bench). *)
let geometric_scale = 1.01

(* Tunable knobs for the sampling harness. *)

(* Size the samples array is pre-allocated to, so no allocation happens on
   the hot path. Must comfortably exceed the number of samples a quota's
   worth of batches can produce. *)
let max_samples = 1_000

(* How long [Time_benchmark.time_analysis] keeps taking samples, in seconds *)
(* TEMP: dropped from 5.0 to 0.5 for faster iteration while exploring perf -
   revert before committing anything real. *)
let quota_secs = 0.5

(* Batch sizes grow by this factor between samples, with a floor of one extra
   call per sample (same as core_bench). *)
let geometric_scale = 1.01

(* Tunable knobs for the sampling harness. *)

(* Size the samples array is pre-allocated to, so no allocation happens on the
   hot path. Must comfortably exceed the number of samples a quota's worth of
   batches can produce. *)
let max_samples = 1_000

(* How long [Time_benchmark.time_analysis] keeps taking samples, in seconds
   (same default quota as core_bench). *)
let quota_secs = 10.0

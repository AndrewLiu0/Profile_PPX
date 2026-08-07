(* Tunable knobs for the sampling harness. *)

(* Size the samples array is pre-allocated to, so no allocation happens on
   the hot path. Must comfortably exceed the number of samples a quota's
   worth of batches can produce. *)
let max_samples = 1_000

(* How long [Time_benchmark.time_analysis] keeps taking samples, in seconds —
   core_bench's default. Both halves of every batch spend from this one
   budget, so it bounds a binding's whole measurement; fast functions stop
   early at [max_samples] instead of using it all. The whole-suite loop is
   PROFILE_ONLY, not a smaller quota. *)
let quota_secs = 10.0

(* Batch sizes grow by this factor between samples, with a floor of one extra
   call per sample (same as core_bench). *)
let geometric_scale = 1.01

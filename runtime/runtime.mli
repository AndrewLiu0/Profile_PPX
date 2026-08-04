module Quota = Quota
module Measurement = Measurement
module Os_counters = Os_counters
module Vma_snapshot = Vma_snapshot
module Memprof = Memprof

(** The trace collector behind the [PROFILE_TRACE] export — exposed for
    consumers that want {!Trace.save}'s on-demand export (the pipeline
    demo prints one mid-run) or the environment variable names without
    hard-coding them. *)
module Trace = Trace

(** Referenced by ppx-generated code: the instrumentation in front of
    every record literal calls {!Type_counts.incr}, so any file
    preprocessed by [ppx_profile] that constructs records needs [Runtime]
    in scope — the same requirement [%profile]'s [Runtime.bench] call
    already imposes. *)
module Type_counts = Type_counts

val set_default_quota : Quota.t -> unit

(** [bench ~file ~line ~function_name f] runs [f ()] once and returns its
    result, so the profiled function still behaves normally. On the outermost
    call it also measures [f] in geometrically growing batches
    ([Measurement.measure]), snapshots {!Os_counters} and {!Vma_snapshot}
    before and after, and prints a combined timing/memory line to stderr.
    Calls made while a measurement is already running (e.g. recursive calls)
    just run [f ()] plain — they are part of the outer measurement. *)
val bench
  :  file:string
  -> line:int
  -> function_name:string
  -> (unit -> 'a)
  -> 'a

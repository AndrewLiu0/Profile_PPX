module Quota = Quota
module Measurement = Measurement
module Os_counters = Os_counters
module Vma_snapshot = Vma_snapshot
module Memprof = Memprof
module Profile_only = Profile_only

(** The trace collector behind the [PROFILE_TRACE] export — exposed for
    consumers that want {!Trace.save}'s on-demand export (the pipeline
    demo prints one mid-run) or the environment variable names without
    hard-coding them. *)
module Trace = Trace

(** Referenced by ppx-generated code: the instrumentation in front of
    every record literal calls {!Type_counts.incr}, and [%profile]
    expands to a {!bench} call — both fully qualified, so a preprocessed
    file needs this library linked, never opened. The rewriter's
    [ppx_runtime_libraries] declaration links it automatically. *)
module Type_counts = Type_counts

val set_default_quota : Quota.t -> unit

(** [bench ~file ~line ~function_name f] runs [f ()] once and returns its
    result, so the profiled function still behaves normally. On the outermost
    call it also measures [f] in geometrically growing batches
    ([Measurement.measure]), snapshots {!Os_counters} and {!Vma_snapshot}
    before and after, and prints a combined timing/memory line to stderr —
    unless the [PROFILE_QUIET] environment variable is set (to anything but
    [""] or ["0"]), which silences the per-call report for runs whose output
    is the trace file rather than the console. Calls made while a
    measurement is already running (e.g. recursive calls) just run [f ()]
    plain — they are part of the outer measurement.

    When the {!Profile_only} filter is set and does not accept
    [~file]/[~function_name], the call runs plain as well: no measurement, no
    trace entry — {!Trace.save}'s merge then keeps the binding's previous
    shelf untouched. *)
val bench
  :  file:string
  -> line:int
  -> function_name:string
  -> (unit -> 'a)
  -> 'a

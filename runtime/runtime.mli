module Quota = Quota
module Measurement = Measurement
module Os_counters = Os_counters
module Vma_snapshot = Vma_snapshot
module Memprof = Memprof
module Trace = Trace
module Profile_only = Profile_only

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

module Quota = Quota
module Measurement = Measurement
module Os_counters = Os_counters
module Vma_snapshot = Vma_snapshot
module Memprof = Memprof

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

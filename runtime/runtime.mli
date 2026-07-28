module Quota = Quota
module Measurement = Measurement

(** [bench ~file ~line ~function_name f] runs [f ()] once and returns its
    result, so the profiled function still behaves normally. On the outermost
    call it also measures [f] in geometrically growing batches
    ([Measurement.measure]) and prints the ns/run estimate to stderr. Calls
    made while a measurement is already running (e.g. recursive calls) just
    run [f ()] plain — they are part of the outer measurement. *)
val bench
  :  file:string
  -> line:int
  -> function_name:string
  -> (unit -> 'a)
  -> 'a

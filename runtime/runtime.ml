module Quota = Quota
module Measurement = Measurement
module Os_counters = Os_counters
module Vma_snapshot = Vma_snapshot
module Memprof = Memprof
module Trace = Trace

(* True while a [bench] measurement is running. Recursive calls (and calls to
   other profiled functions made during the measurement) must run plain*)
let currently_benchmarking = ref false

(* Overrides the quota every subsequent [bench] call uses. *)
let default_quota = ref Quota.default
let set_default_quota q = default_quota := q

let bench ~file ~line ~function_name f =
  if !currently_benchmarking
  then f ()
  else (
    currently_benchmarking := true;
    Fun.protect
      ~finally:(fun () -> currently_benchmarking := false)
      (fun () ->
        let os_before = Os_counters.snapshot () in
        let vma_before = Vma_snapshot.snapshot () in
        (* Bracketing the leak table around this whole call - the direct
           run plus every batch [Measurement.measure] takes - attributes
           what stayed outstanding to this binding rather than to the
           program at large. Safe to snapshot here and below: no tracker is
           active at either point, so building the (symbolicating, and
           itself allocating) snapshot cannot pollute what it measures. *)
        let leaks_before = Memprof.Leak_report.create () in
        let result = f () in
        let measurement =
          Measurement.measure ~quota:!default_quota ~name:function_name (fun () ->
            ignore (Sys.opaque_identity (f ())))
        in
        let os_delta = Os_counters.diff (Os_counters.snapshot ()) os_before in
        let new_vmas =
          Vma_snapshot.new_regions
            ~baseline:vma_before
            ~current:(Vma_snapshot.snapshot ())
        in
        let leaks =
          Memprof.Leak_report.diff
            ~baseline:leaks_before
            ~current:(Memprof.Leak_report.create ())
        in
        Trace.record ~file ~line ~function_name ~leaks measurement;
        Printf.eprintf
          "[profile] %s:%d %s\n\
          \  rss %+dKiB (peak %+dKiB, anon %+dKiB, file %+dKiB, shmem \
           %+dKiB)\n\
          \  swap %+dKiB | page-table %+dKiB\n\
          \  faults %+d minor %+d major | ctxt switches %+d voluntary %+d \
           involuntary\n\
          \  %d new VMA%s\n\
           %!"
          file
          line
          (Measurement.to_string_hum measurement)
          os_delta.rss
          os_delta.peak_rss
          os_delta.rss_anon
          os_delta.rss_file
          os_delta.rss_shmem
          os_delta.swap
          os_delta.pte
          os_delta.minor_faults
          os_delta.major_faults
          os_delta.voluntary_ctxt_switches
          os_delta.nonvoluntary_ctxt_switches
          (List.length new_vmas)
          (if List.length new_vmas = 1 then "" else "s");
        result))
;;

module Quota = Quota
module Measurement = Measurement
module Os_counters = Os_counters
module Vma_snapshot = Vma_snapshot
module Memprof = Memprof
module Trace = Trace
module Type_counts = Type_counts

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
    (* Record counting is confined to this span too - any plain helper
       function this call reaches, %profile'd or not, has its record
       literals counted for as long as this flag is up. See
       [Type_counts]'s module doc for why the gate lives there rather
       than in the ppx. *)
    Type_counts.set_active true;
    Fun.protect
      ~finally:(fun () ->
        currently_benchmarking := false;
        Type_counts.set_active false)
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
        (* Record-construction counts bracket only the measured batches
           below - NOT the direct run above - because that is the exact
           window the memprof stats and [sizes] observe (trackers only
           run inside [Benchmark.analysis]'s batches). Same window, same
           header-free words: the per-type rows can then be read as a
           decomposition of the books beside them. The leak bracket is
           deliberately wider (direct run included): it answers for the
           whole call, not for the measurement. *)
        let types_before = Type_counts.create () in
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
        let types =
          Type_counts.diff ~baseline:types_before ~current:(Type_counts.create ())
        in
        Trace.record ~file ~line ~function_name ~leaks ~types measurement;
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

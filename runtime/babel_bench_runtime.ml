module Quota = Quota
module Measurement = Measurement
module Os_counters = Os_counters
module Vma_snapshot = Vma_snapshot
module Memprof = Memprof
module Trace = Trace
module Profile_only = Profile_only
module Type_counts = Type_counts

(* True while a [bench] measurement is running. Recursive calls (and calls to
   other profiled functions made during the measurement) must run plain *)
let currently_benchmarking = ref false

(* The PROFILE_ONLY filter, read once: the variable can't change mid-run, and
   [bench] is on the hot path of every profiled call. *)
let profile_only = lazy (Profile_only.from_env ())

(* A typo'd PROFILE_ONLY pattern silently measuring nothing looks exactly
   like a very fast rerun — even beside patterns that worked — so every
   pattern that never matched is named in a warning at exit. *)
let profile_only_hits : (string, unit) Hashtbl.t = Hashtbl.create 8

let () =
  at_exit (fun () ->
    match Lazy.force profile_only with
    | None -> ()
    | Some filter ->
      (match
         List.filter
           (fun p -> not (Hashtbl.mem profile_only_hits p))
           (Profile_only.pattern_texts filter)
       with
       | [] -> ()
       | unmatched ->
         Printf.eprintf
           "[profile] %s: no profiled binding matched %s\n%!"
           Profile_only.env_var
           (String.concat ", " unmatched)))
;;

let should_measure ~file ~function_name =
  match Lazy.force profile_only with
  | None -> true
  | Some filter ->
    (match Profile_only.first_match filter ~file ~function_name with
     | Some pattern ->
       Hashtbl.replace profile_only_hits pattern ();
       true
     | None -> false)
;;

(* PROFILE_QUIET silences the per-call console report — demo.sh sets it so
   the viewer is the only voice. The at-exit typo warning above is exempt: a
   filter that matched nothing is an error, not chatter. *)
let quiet =
  lazy
    (match Sys.getenv_opt "PROFILE_QUIET" with
     | None | Some "" | Some "0" -> false
     | Some _ -> true)
;;

(* Overrides the quota every subsequent [bench] call uses. *)
let default_quota = ref Quota.default
let set_default_quota q = default_quota := q

(* The harness's own per-call cost: a do-nothing closure pushed through the
   same [Measurement.measure] path as every profiled binding, so a shelf's
   slope can be read against the floor below which it is all harness. The
   [Sys.opaque_identity] around the closure stops the optimizer from
   discovering the body is empty and timing an empty loop instead of a real
   closure call. Forced on the first real measurement — a fully filtered run
   never pays for it — and bounded by [Defaults.max_samples], so it costs
   well under the quota. *)
let harness_floor =
  lazy
    (let noop = Sys.opaque_identity (fun () -> ()) in
     let floor =
       Measurement.measure
         ~quota:!default_quota
         ~name:"harness floor"
         (fun () -> ignore (Sys.opaque_identity (noop ())))
     in
     Trace.set_harness_floor floor;
     if not (Lazy.force quiet)
     then
       Printf.eprintf
         "[profile] harness floor: %.2fns/call (%d samples)\n%!"
         (Measurement.ns_per_call floor)
         (Measurement.sample_count floor);
     floor)
;;

let bench ~file ~line ~function_name f =
  if !currently_benchmarking || not (should_measure ~file ~function_name)
  then f ()
  else (
    currently_benchmarking := true;
    (* Record counting is confined to this span too - any plain helper
       function this call reaches, %profile'd or not, has its record literals
       counted for as long as this flag is up. See [Type_counts]'s module doc
       for why the gate lives there rather than in the ppx. *)
    Type_counts.set_active true;
    Fun.protect
      ~finally:(fun () ->
        currently_benchmarking := false;
        Type_counts.set_active false)
      (fun () ->
        (* Before the snapshots below, so the floor measurement's own memory
           churn lands in the "before" and cancels out of this call's deltas. *)
        let (_ : Measurement.t) = Lazy.force harness_floor in
        let os_before = Os_counters.snapshot () in
        let vma_before = Vma_snapshot.snapshot () in
        (* Bracketing the leak table around this whole call - the direct run
           plus every batch [Measurement.measure] takes - attributes what
           stayed outstanding to this binding rather than to the program at
           large. Safe to snapshot here and below: no tracker is active at
           either point, so building the (symbolicating, and itself
           allocating) snapshot cannot pollute what it measures. *)
        let leaks_before = Memprof.Leak_report.create () in
        let result = f () in
        (* Record-construction counts bracket only the measured batches
           below - NOT the direct run above - because that is the exact
           window the memprof stats and [sizes] observe (trackers only run
           inside [Benchmark.analysis]'s tracked batch halves, and analysis
           suspends counting for the bare halves). Same window, same
           header-free words: the per-type rows can then be read as a
           decomposition of the books beside them. The leak bracket is
           deliberately wider (direct run included): it answers for the whole
           call, not for the measurement. *)
        let types_before = Type_counts.create () in
        let measurement =
          Measurement.measure
            ~quota:!default_quota
            ~name:function_name
            (fun () -> ignore (Sys.opaque_identity (f ())))
        in
        let os_delta =
          Os_counters.diff (Os_counters.snapshot ()) os_before
        in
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
          Type_counts.diff
            ~baseline:types_before
            ~current:(Type_counts.create ())
        in
        Trace.record ~file ~line ~function_name ~leaks ~types measurement;
        if not (Lazy.force quiet)
        then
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

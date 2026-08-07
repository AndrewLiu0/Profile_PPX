open Core

(* main benchmarking logic takes in unit -> unit thunk and samples it n times *)

(* Countdown for the inner sampling loop. Counting down to zero (rather than
   up to [n] like in core_bench); makes the loop's exit test a comparison
   against a constant, so no loop bound has to stay live across the call to
   the thunk. The counter is a plain [int]: tagged-int decrement and compare
   are single instructions, whereas an [Int64] counter is re-boxed (a 24-byte
   allocation) on every iteration under this compiler (tested on my
   environemnt and was faster, it seems that core_bench runs on a different
   environment). *)
module Countdown = struct
  type t = int ref

  let start n : t = ref n
  let[@inline] still_running (t : t) = !t > 0
  let[@inline] tick (t : t) = decr t
end

(* Kept out-of-line so register pressure from the surrounding sampling code
   is not spilled and reloaded inside the timed loop - inspired by core_bench *)
let[@inline never] [@specialise never] [@local never] sample_thunk
  ~thunk
  ~runs
  =
  let remaining = Countdown.start runs in
  while Countdown.still_running remaining do
    (thunk () : unit);
    Countdown.tick remaining
  done
;;

(* Each batch size is run twice back to back — once bare for the time column,
   once under the memprof tracker for the memory columns — rather than once
   with both: a live tracker (sampling_rate 1.0) taxes the timed loop ~20ns
   on EVERY iteration, safepoint polls included, so even allocation-free code
   pays an order of magnitude more than the ~1ns costs the slopes exist to
   resolve. Row [i]'s memory numbers come from the same [runs] as its nanos,
   so the fits' pairing against the [runs] predictor is unchanged. The one
   approximation: GC-count nuisance columns describe the tracked half, which
   allocates slightly more (the tracker's own callbacks) than the bare half
   the time came from.

   The halves are interleaved rather than sequenced as two whole passes, and
   that is what keeps the quota in charge of wall clock: sequenced, a cheap
   thunk's bare pass books [max_samples] batches' worth of calls in
   milliseconds and the tracked replay then costs an unbounded multiple of
   the quota; interleaved, the tracked halves spend from the same quota the
   schedule grows under. [total_runs] counts each size once — a [Num_calls]
   quota schedules that many calls, each made twice. *)
let analysis ?(quota = Quota.default) to_evaluate =
  let results =
    Array.init Defaults.max_samples ~f:(fun _ -> Sample_structure.create ())
  in
  let index = ref 0 in
  let batch = ref 0 in
  let total_runs = ref 0 in
  let start_of_benchmarking = Time_float.now () in
  let quota_max_count = Quota.max_count quota in
  (* Record counting is suspended for the bare half and restored (not blindly
     re-enabled: the harness-floor measurement runs outside [bench]'s window)
     for the tracked half, so counts keep covering exactly the batches the
     memory books observe. *)
  let counting_records = Type_counts.is_active () in
  while
    (not
       (Quota.fulfilled
          quota
          ~start:start_of_benchmarking
          ~num_calls:!total_runs))
    && !index < Defaults.max_samples
  do
    let current_runs = !batch in
    Type_counts.set_active false;
    let start_time = Time_float.now () in
    sample_thunk ~thunk:to_evaluate ~runs:current_runs;
    let end_time = Time_float.now () in
    Type_counts.set_active counting_records;
    let tracker = Memprof.start_gc_tracker () in
    sample_thunk ~thunk:to_evaluate ~runs:current_runs;
    let memprof_stats = Memprof.stop_gc_tracker tracker in
    let elapsed_time = Time_float.diff end_time start_time in
    let elapsed_nanos =
      Int63.of_float (Time_float.Span.to_ns elapsed_time)
    in
    results.(!index).runs <- current_runs;
    results.(!index).nanos <- elapsed_nanos;
    results.(!index).memprof_stats <- memprof_stats;
    index := !index + 1;
    total_runs := !total_runs + current_runs;
    (* Grow the batch geometrically, but by at least one call, so samples
       spread over many distinct batch sizes; a constant batch size would
       leave the regression a single x-value and no slope to fit. Clamped so
       a [Num_calls] quota is never overshot. The counter starts at 0, so the
       first sample runs the thunk zero times — that batch is load-bearing:
       it measures pure harness overhead and is what identifies the intercept
       (the "one" predictor) in the regression. Do not "fix" it to start
       at 1. *)
    let next_geometric =
      Float.iround_towards_zero_exn
        (Float.of_int current_runs *. Defaults.geometric_scale)
    in
    let next = Int.max next_geometric (current_runs + 1) in
    batch := Int.min next (quota_max_count - !total_runs)
  done;
  let total_samples = !index in
  Array.sub results ~pos:0 ~len:total_samples
;;

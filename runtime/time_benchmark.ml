open Core
(* main benchmarking logic

   takes in unit -> unit thunk and samples it n times

   1.) need to store our results somewhere; an array is fine -pre-allocate a
   size for the array, say, 1,000 (much larger than needed) so no GC
   allocations occur on the hot path

   if using an array
*)

(* Countdown for the inner sampling loop. Counting down to zero (rather than
   up to [n]) makes the loop's exit test a comparison against a constant, so
   no loop bound has to stay live across the call to the thunk. The counter is
   a plain [int]: tagged-int decrement and compare are single instructions,
   whereas an [Int64] counter is re-boxed (a 24-byte allocation) on every
   iteration under this compiler. *)
module Countdown = struct
  type t = int ref

  let start n : t = ref n
  let[@inline] still_running (t : t) = !t > 0
  let[@inline] tick (t : t) = decr t
end

(* Kept out-of-line so register pressure from the surrounding sampling code
   is not spilled and reloaded inside the timed loop. *)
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

let time_analysis ~to_evaluate ~iterations =
  let results =
    Array.init Defaults.max_samples ~f:(fun _ -> Sample_structure.create ())
  in
  let index = ref 0 in
  let runs = ref 0 in
  let start_of_benchmarking = Time_float.now () in
  let quota = Time_float.Span.of_sec Defaults.quota_secs in
  while
    !index < Defaults.max_samples
    && Time_float.Span.( < )
         (Time_float.diff (Time_float.now ()) start_of_benchmarking)
         quota
  do
    let start_time = Time_float.now () in
    sample_thunk ~thunk:to_evaluate ~runs:iterations;
    let end_time = Time_float.now () in
    let elapsed_time = Time_float.diff end_time start_time in
    let elapsed_nanos = Int63.of_float (Time_float.Span.to_ns elapsed_time) in
    results.(!index).runs <- iterations;
    results.(!index).nanos <- elapsed_nanos;
    index := !index + 1;
    runs := !runs + iterations
  done;
  let end_of_benchmarking = Time_float.now () in
  let _total_time = Time_float.diff end_of_benchmarking start_of_benchmarking in
  let total_samples = !index in
  Array.sub results ~pos:0 ~len:total_samples
;;

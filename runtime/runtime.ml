(* Re-export the benchmarking modules so code outside this library (e.g. the
   ppx's generated calls) can reach them as [Runtime.Measurement] etc. —
   [runtime.ml] is the library's interface module, so siblings are otherwise
   hidden. Same pattern as core_bench's bench.ml. *)
module Quota = Quota
module Measurement = Measurement

(* True while a [bench] measurement is running. Recursive calls (and calls to
   other profiled functions made during the measurement) must run plain:
   their cost is already part of the outer measurement, and benchmarking each
   one individually would nest benchmarks inside benchmarks. *)
let currently_benchmarking = ref false

let bench ~file ~line ~function_name f =
  if !currently_benchmarking
  then f ()
  else (
    currently_benchmarking := true;
    Fun.protect
      ~finally:(fun () -> currently_benchmarking := false)
      (fun () ->
        let result = f () in
        let measurement =
          Measurement.measure ~name:function_name (fun () ->
            ignore (Sys.opaque_identity (f ())))
        in
        Printf.eprintf
          "[profile] %s:%d %s\n%!"
          file
          line
          (Measurement.to_string_hum measurement);
        result))
;;

open Core

type t =
  { name : string
  ; samples : Sample_structure.t array
  }

let measure ?quota ~name to_evaluate =
  let samples = Benchmark.analysis ?quota to_evaluate in
  { name; samples }
;;

let sample_count t = Array.length t.samples

(* TODO : create scatter plot using this data *)

(* Each sample is a point on a scatter plot: x = calls in the batch, y =
   nanos the whole batch took. If one call costs [slope] nanos, batches lie
   on the line [y = slope * x], and the least-squares best fit of that line
   through the origin is

   slope = sum (x * y) / sum (x * x)

   Per-sample overhead (clock reads, loop setup) doesn't grow with x, so it
   falls into the residuals instead of biasing the slope. This is the
   single-predictor closed form of the matrix OLS that core_bench runs. *)
let ns_per_call t =
  let slope_numerator = ref 0. in
  let slope_denominator = ref 0. in
  Array.iter t.samples ~f:(fun (s : Sample_structure.t) ->
    let x = Float.of_int s.runs in
    let y = Int63.to_float s.nanos in
    slope_numerator := !slope_numerator +. (x *. y);
    slope_denominator := !slope_denominator +. (x *. x));
  !slope_numerator /. !slope_denominator
;;

(* Pick a readable unit for a per-call time: 1355.2 ns reads better as
   "1.36us", and 50_194_925.6 ns as "50.19ms" *)
let nanos_to_string_hum nanos =
  if Float.( < ) nanos 1_000.
  then sprintf "%.2fns" nanos
  else if Float.( < ) nanos 1_000_000.
  then sprintf "%.2fus" (nanos /. 1_000.)
  else if Float.( < ) nanos 1_000_000_000.
  then sprintf "%.2fms" (nanos /. 1_000_000.)
  else sprintf "%.2fs" (nanos /. 1_000_000_000.)
;;

let to_string_hum t =
  sprintf
    "%s: %s/call (%d samples)"
    t.name
    (nanos_to_string_hum (ns_per_call t))
    (sample_count t)
;;

(* TODO: export for when we are ready to visualize results *)
let to_yojson t : Yojson.Safe.t =
  let sample_to_json (s : Sample_structure.t) =
    `Assoc [ "runs", `Int s.runs; "nanos", `Int (Int63.to_int_exn s.nanos) ]
  in
  `Assoc
    [ "name", `String t.name
    ; "ns_per_call", `Float (ns_per_call t)
    ; ( "samples"
      , `List (Array.to_list (Array.map t.samples ~f:sample_to_json)) )
    ]
;;

let save_json t ~filename = Yojson.Safe.to_file filename (to_yojson t)

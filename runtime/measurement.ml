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

(* Every sample is a row of named columns: "runs" and "nanos" live on the
   sample itself, and every other name is one of [Memprof.Stat.metrics].
   All fitting and reporting below works over column names, so a counter
   added to that list needs no change in this file. *)
let column_value (s : Sample_structure.t) name =
  match name with
  | "runs" -> Float.of_int s.runs
  | "nanos" -> Int63.to_float s.nanos
  | _ ->
    (match
       List.Assoc.find
         (Memprof.Stat.metrics s.memprof_stats)
         name
         ~equal:String.equal
     with
     | Some value -> value
     | None -> failwithf "Measurement: unknown metric %S" name ())
;;

(* Time first, then whatever the memory profiler reports. All samples carry
   the same metric names, so the first sample is as good as any. *)
let metric_names t =
  let memory_metrics =
    if sample_count t = 0
    then []
    else List.map (Memprof.Stat.metrics t.samples.(0).memprof_stats) ~f:fst
  in
  "nanos" :: memory_metrics
;;

module Model = struct
  (* Which columns play which role: fit
     [response = sum (coeff_i * predictor_i)]. A model is data, so growing
     the analysis means listing more names, not writing new fitting code. *)
  type nonrec t =
    { response : string
    ; predictors : string list
    }

  (* The per-call cost model every metric uses today: batches of x calls
     cost [slope * x], so the fitted slope is the per-call cost. *)
  let per_call ~response = { response; predictors = [ "runs" ] }
end

(* Each sample is a point on a scatter plot: x = a predictor column, y = the
   response column. If one call costs [slope] units, batches lie on the line
   [y = slope * x], and the least-squares best fit of that line through the
   origin is

   slope = sum (x * y) / sum (x * x)

   Per-sample overhead (clock reads, loop setup) doesn't grow with x, so it
   falls into the residuals instead of biasing the slope. This is the
   single-predictor closed form of the matrix OLS that core_bench runs; a
   multi-predictor model slots in behind this same signature by replacing
   the closed form with the general normal-equations solve. *)
let fit t (model : Model.t) : (string * float) list =
  match model.Model.predictors with
  | [ predictor ] ->
    let slope_numerator = ref 0. in
    let slope_denominator = ref 0. in
    Array.iter t.samples ~f:(fun s ->
      let x = column_value s predictor in
      let y = column_value s model.Model.response in
      slope_numerator := !slope_numerator +. (x *. y);
      slope_denominator := !slope_denominator +. (x *. x));
    [ predictor, !slope_numerator /. !slope_denominator ]
  | _ ->
    failwith
      "Measurement.fit: multi-predictor models are not implemented yet"
;;

let slope_per_call t ~response =
  match fit t (Model.per_call ~response) with
  | [ (_, slope) ] -> slope
  | _ -> assert false
;;

let ns_per_call t = slope_per_call t ~response:"nanos"

let per_call_slopes t =
  List.map (metric_names t) ~f:(fun name ->
    name, slope_per_call t ~response:name)
;;

(* Summary metrics are running maxima, not counters: each sample carries
   the value as of its end, and the measurement reports the largest seen. *)
let summary t =
  if sample_count t = 0
  then []
  else
    List.map
      (Memprof.Stat.summary_metrics t.samples.(0).memprof_stats)
      ~f:(fun (name, first) ->
        ( name
        , Array.fold t.samples ~init:first ~f:(fun acc s ->
            match
              List.Assoc.find
                (Memprof.Stat.summary_metrics s.memprof_stats)
                name
                ~equal:String.equal
            with
            | Some v -> Float.max acc v
            | None -> acc) ))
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

(* Counts (allocations, words, GC cycles) read better with magnitude
   suffixes once they get big: 1_000_000 words as "1.00M" *)
let count_to_string_hum count =
  if Float.( < ) count 1_000.
  then sprintf "%.2f" count
  else if Float.( < ) count 1_000_000.
  then sprintf "%.2fk" (count /. 1_000.)
  else if Float.( < ) count 1_000_000_000.
  then sprintf "%.2fM" (count /. 1_000_000.)
  else sprintf "%.2fG" (count /. 1_000_000_000.)
;;

(* One line per fitted slope — time first, then the memory metrics. The
   metric name is the unit ("4.00 minor_allocs/call"). Metrics whose slope
   rounds to 0.00 are omitted: for most functions most counters are exactly
   zero, and seven lines of zeros drown the ones that matter. *)
let to_string_hum t =
  let line (name, slope) =
    match name with
    | "nanos" ->
      Some
        (sprintf
           "%s: %s/call (%d samples)"
           t.name
           (nanos_to_string_hum slope)
           (sample_count t))
    | _ ->
      if Float.( < ) (Float.abs slope) 0.005
      then None
      else
        Some
          (sprintf "%s: %s %s/call" t.name (count_to_string_hum slope) name)
  in
  String.concat
    ~sep:"\n"
    (List.filter_map (per_call_slopes t) ~f:line
     @ List.map (summary t) ~f:(fun (name, v) ->
         sprintf "%s: %s %s" t.name (count_to_string_hum v) name))
;;

(* The two halves of the JSON export, exposed separately so [Trace] can
   assemble babel_trace.json shelves (which add file/line and rename
   "name" to "function") from the same encoding. *)
let per_call_to_yojson t : Yojson.Safe.t =
  `Assoc
    (List.map (per_call_slopes t) ~f:(fun (name, slope) ->
       name, `Float slope))
;;

let samples_to_yojson t : Yojson.Safe.t =
  let names = metric_names t in
  let sample_to_json (s : Sample_structure.t) =
    `Assoc
      (("runs", `Int s.runs)
       :: List.map names ~f:(fun name -> name, `Float (column_value s name))
      )
  in
  `List (Array.to_list (Array.map t.samples ~f:sample_to_json))
;;

let summary_to_yojson t : Yojson.Safe.t =
  `Assoc (List.map (summary t) ~f:(fun (name, v) -> name, `Float v))
;;

let to_yojson t : Yojson.Safe.t =
  `Assoc
    [ "name", `String t.name
    ; "per_call", per_call_to_yojson t
    ; "summary", summary_to_yojson t
    ; "samples", samples_to_yojson t
    ]
;;

let save_json t ~filename = Yojson.Safe.to_file filename (to_yojson t)
